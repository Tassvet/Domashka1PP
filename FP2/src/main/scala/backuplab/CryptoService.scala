package backuplab

import java.security.SecureRandom
import java.util.Base64
import javax.crypto.Cipher
import javax.crypto.spec.{GCMParameterSpec, SecretKeySpec}
import scala.util.{Success, Try}

object CryptoService {
  private[backuplab] val keySizeBytes = 32
  private[backuplab] val ivSizeBytes = 12
  private val keyGroupSize = 4
  // 43 символа Base64URL для 32 байт ключа и 10 разделителей между группами
  private val groupedKeyLength = 53
  private val authenticationTagBits = 128
  private lazy val random = new SecureRandom()

  def generateKey(): IO[Array[Byte]] = {
    IO.delay(randomBytes(keySizeBytes))
  }

  // вызывается внутри IO при записи зашифрованного контейнера
  private[backuplab] def generateIvNow(): Array[Byte] = {
    randomBytes(ivSizeBytes)
  }

  private def randomBytes(length: Int): Array[Byte] = {
    val bytes = new Array[Byte](length)
    random.nextBytes(bytes)
    bytes
  }

  def keyToText(key: Array[Byte]): String = {
    val encoder = Base64.getUrlEncoder.withoutPadding()
    val encoded = encoder.encodeToString(key)
    encoded.grouped(keyGroupSize).mkString("-")
  }

  def textToKey(text: String): Either[AppError, Array[Byte]] = {
    val compact = text.filterNot(symbol => symbol.isWhitespace)
    val encoded = removeGroupSeparators(compact)
    val decoded = Try(Base64.getUrlDecoder.decode(encoded))

    decoded match {
      case Success(key) if key.length == keySizeBytes => Right(key)
      case _ => Left(AppError.InvalidKey)
    }
  }

  private def removeGroupSeparators(text: String): String = {
    if (text.length != groupedKeyLength) text
    else {
      val groupWithSeparator = keyGroupSize + 1
      val positions = (keyGroupSize until groupedKeyLength by groupWithSeparator).toSet
      val formattedKey = positions.forall(index => text.charAt(index) == '-')

      if (!formattedKey) text
      else {
        // дефис внутри самой группы может быть частью ключа
        val result = new StringBuilder
        for (index <- text.indices if !positions.contains(index)) {
          result.append(text.charAt(index))
        }
        result.toString
      }
    }
  }

  private[backuplab] def encryptionCipher(key: Array[Byte], iv: Array[Byte]): Cipher = {
    cipher(Cipher.ENCRYPT_MODE, key, iv)
  }

  private[backuplab] def decryptionCipher(key: Array[Byte], iv: Array[Byte]): Cipher = {
    cipher(Cipher.DECRYPT_MODE, key, iv)
  }

  // создание шифра выполняется в отложенной операции контейнера
  private def cipher(mode: Int, key: Array[Byte], iv: Array[Byte]): Cipher = {
    val result = Cipher.getInstance("AES/GCM/NoPadding")
    val secretKey = new SecretKeySpec(key, "AES")
    val parameters = new GCMParameterSpec(authenticationTagBits, iv)
    result.init(mode, secretKey, parameters)
    result
  }
}
