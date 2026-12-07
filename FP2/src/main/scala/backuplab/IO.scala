package backuplab

import scala.util.Try
import scala.util.control.TailCalls.{TailRec, done, tailcall}

// IO хранит действие. Вычисление начинается только при запуске.
final class IO[A] private (private val action: () => TailRec[A]) {
  def map[B](change: A => B): IO[B] = {
    flatMap { value =>
      IO.pure(change(value))
    }
  }

  def flatMap[B](next: A => IO[B]): IO[B] = {
    new IO(() => {
      // tailcall даёт выполнять длинные цепочки без роста стека вызовов
      val firstStep = tailcall(action())
      firstStep.flatMap { value =>
        val nextStep = next(value)
        tailcall(nextStep.action())
      }
    })
  }

  def attempt: IO[Try[A]] = {
    IO.delay(Try(action().result))
  }

  def guarantee(cleanup: IO[Unit]): IO[A] = {
    IO.delay {
      try action().result
      finally cleanup.action().result
    }
  }

  def unsafeRun(): A = action().result
}

object IO {
  def delay[A](action: => A): IO[A] = {
    new IO(() => done(action))
  }

  def pure[A](value: A): IO[A] = {
    new IO(() => done(value))
  }

  // строим цепочку действий, которая выполнит их по одному в порядке списка
  def traverse[A, B](items: List[A])(action: A => IO[B]): IO[List[B]] = {
    val emptyResults = pure(List.empty[B])
    val collectReversed = items.foldLeft(emptyResults) { (previous, item) =>
      for {
        results <- previous
        result <- action(item)
      } yield result :: results
    }
    collectReversed.map(results => results.reverse)
  }
}

// IOResult содержит отложенное действие, результат которого может быть ошибкой
final case class IOResult[A](run: IO[Either[AppError, A]]) {
  def map[B](change: A => B): IOResult[B] = {
    val updated = run.map { result =>
      result.map(change)
    }
    IOResult(updated)
  }

  def flatMap[B](next: A => IOResult[B]): IOResult[B] = {
    val nextAction = run.flatMap {
      case Right(value) => next(value).run
      case Left(error) => IO.pure(Left(error))
    }
    IOResult(nextAction)
  }
}

object IOResult {
  def pure[A](value: A): IOResult[A] = fromEither(Right(value))

  def fromEither[A](result: Either[AppError, A]): IOResult[A] = {
    IOResult(IO.pure(result))
  }

  def effect[A](action: IO[A]): IOResult[A] = {
    val successfulAction: IO[Either[AppError, A]] = action.map { value =>
      Right(value)
    }
    IOResult(successfulAction)
  }

  def delay[A](action: => Either[AppError, A]): IOResult[A] = {
    IOResult(IO.delay(action))
  }
}
