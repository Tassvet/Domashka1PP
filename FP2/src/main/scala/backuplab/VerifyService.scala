package backuplab

import java.nio.file.Files
import scala.collection.mutable.ListBuffer
import IOResult.{effect, fromEither}

object VerifyService {
  def verify(session: StorageSession): IO[VerifyResult] = {
    IO.delay(session.data).flatMap { data =>
      val metadataErrors = checkMetadata(data)
      val blocks = groupRevisionsByBlock(data.revisions)
      val checks = IO.traverse(blocks.toList) { case (blockPath, revisions) =>
        checkBlock(session, blockPath, revisions, data.hashAlgorithm)
      }

      checks.map { results =>
        val blockErrors = results.collect { case Left(error) => error }
        val errors = metadataErrors ++ blockErrors ++ missingBlockErrors(data.revisions)
        VerifyResult(blocks.size, errors.distinct)
      }
    }
  }

  private def checkMetadata(data: StorageData): List[AppError] = {
    val errors = ListBuffer.empty[AppError]
    val versionIds = data.versions.map(version => version.id)
    val uniqueIds = versionIds.toSet
    if (uniqueIds.size != versionIds.size) {
      errors += AppError.DuplicateVersions
    }

    for (revision <- data.revisions if !uniqueIds.contains(revision.versionId)) {
      errors += AppError.UnknownVersion(revision.relativePath, revision.versionId)
    }
    errors.toList
  }

  private def missingBlockErrors(revisions: List[FileRevision]): List[AppError] = {
    val withoutBlock = revisions.filter { revision =>
      revision.changeType != ChangeType.DELETED && revision.dataFile.isEmpty
    }
    withoutBlock.map(revision => AppError.MissingData(revision.relativePath))
  }

  private def groupRevisionsByBlock(revisions: List[FileRevision]): Map[String, List[FileRevision]] = {
    val links = for {
      revision <- revisions
      blockPath <- revision.dataFile.toList
    } yield (blockPath, revision)

    // у нескольких записей может быть один и тот же блок
    val linksByPath = links.groupBy { case (path, _) => path }
    linksByPath.map { case (path, blockLinks) =>
      val matchingRevisions = blockLinks.map { case (_, revision) => revision }
      (path, matchingRevisions)
    }
  }

  private def checkBlock(
      session: StorageSession,
      relativePath: String,
      revisions: List[FileRevision],
      hashAlgorithm: String
  ): IO[Either[AppError, Unit]] = {
    val result = for {
      path <- IOResult.delay(FileHelper.safePath(session.workDirectory, relativePath))
      exists <- effect(IO.delay(Files.isRegularFile(path)))
      _ <- fromEither(if (exists) Right(()) else Left(AppError.MissingData(relativePath)))
      hash <- IOResult(HashService.calculate(path, hashAlgorithm))
      allHashesMatch = revisions.forall(revision => revision.hash == hash)
      _ <- fromEither(if (allHashesMatch) Right(()) else Left(AppError.HashMismatch(relativePath)))
    } yield ()
    result.run
  }
}
