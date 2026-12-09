
package secure

import javax.crypto.{
  AEADBadTagException,
  Cipher,
  SecretKey
}
import javax.crypto.spec.GCMParameterSpec

import java.nio.ByteBuffer
import java.security.GeneralSecurityException
import java.security.SecureRandom

object AESLock:

  private val magic = Array[Byte](
    0x46, 0x45, 0x41, 0x31
  )

  private val saltSize = 16
  private val nonceSize = 12
  private val tagSize = 16

  private val random = new SecureRandom()

  private def newNonce(): Array[Byte] =
    val nonce = new Array[Byte](nonceSize)
    random.nextBytes(nonce)
    nonce

  private def createCipher(
                            mode: Int,
                            key: SecretKey,
                            nonce: Array[Byte]
                          ): Cipher =

    val cipher = Cipher.getInstance("AES/GCM/NoPadding")

    cipher.init(
      mode,
      key,
      new GCMParameterSpec(128, nonce)
    )

    cipher.updateAAD(magic)
    cipher

  // Password-based encryption

  def encrypt(
               data: Array[Byte],
               password: Array[Char]
             ): Array[Byte] =

    require(data != null, "Data is required.")

    val salt = AESKey.newSalt()
    val nonce = newNonce()
    val key = AESKey.derive(password, salt)

    try
      val cipher = createCipher(
        Cipher.ENCRYPT_MODE,
        key,
        nonce
      )

      val encrypted = cipher.doFinal(data)

      ByteBuffer.allocate(
          magic.length + salt.length + nonce.length + encrypted.length
        )
        .put(magic)
        .put(salt)
        .put(nonce)
        .put(encrypted)
        .array()

    catch
      case ex: GeneralSecurityException =>
        throw new SecurityException("Encryption failed.")

  def decrypt(
               envelope: Array[Byte],
               password: Array[Char]
             ): Array[Byte] =

    require(envelope != null, "Encrypted data is required.")
    require(password != null && password.nonEmpty, "Password is required.")

    val minimumSize =
      magic.length + saltSize + nonceSize + tagSize

    if envelope.length < minimumSize then
      throw new SecurityException("Invalid encrypted data.")

    val buffer = ByteBuffer.wrap(envelope)

    val header = new Array[Byte](magic.length)
    buffer.get(header)

    if !java.security.MessageDigest.isEqual(header, magic) then
      throw new SecurityException("Invalid encrypted data.")

    val salt = new Array[Byte](saltSize)
    val nonce = new Array[Byte](nonceSize)

    buffer.get(salt)
    buffer.get(nonce)

    val encrypted = new Array[Byte](buffer.remaining())
    buffer.get(encrypted)

    try
      val key = AESKey.derive(password, salt)

      val cipher = createCipher(
        Cipher.DECRYPT_MODE,
        key,
        nonce
      )

      cipher.doFinal(encrypted)

    catch
      case _: AEADBadTagException =>
        throw new SecurityException(
          "Invalid password or modified encrypted data."
        )

      case _: GeneralSecurityException =>
        throw new SecurityException("Decryption failed.")

  // Existing AES key encryption

  def encryptWithKey(
                      data: Array[Byte],
                      key: SecretKey
                    ): Array[Byte] =

    require(data != null, "Data is required.")
    require(key != null, "AES key is required.")

    val nonce = newNonce()

    try
      val cipher = createCipher(
        Cipher.ENCRYPT_MODE,
        key,
        nonce
      )

      val encrypted = cipher.doFinal(data)

      ByteBuffer.allocate(nonce.length + encrypted.length)
        .put(nonce)
        .put(encrypted)
        .array()

    catch
      case _: GeneralSecurityException =>
        throw new SecurityException("Encryption failed.")

  def decryptWithKey(
                      encrypted: Array[Byte],
                      key: SecretKey
                    ): Array[Byte] =

    require(encrypted != null, "Encrypted data is required.")
    require(key != null, "AES key is required.")

    if encrypted.length < nonceSize + tagSize then
      throw new SecurityException("Invalid encrypted data.")

    val buffer = ByteBuffer.wrap(encrypted)

    val nonce = new Array[Byte](nonceSize)
    buffer.get(nonce)

    val ciphertext = new Array[Byte](buffer.remaining())
    buffer.get(ciphertext)

    try
      val cipher = createCipher(
        Cipher.DECRYPT_MODE,
        key,
        nonce
      )

      cipher.doFinal(ciphertext)

    catch
      case _: AEADBadTagException =>
        throw new SecurityException(
          "Invalid key or modified encrypted data."
        )

      case _: GeneralSecurityException =>
        throw new SecurityException("Decryption failed.")
