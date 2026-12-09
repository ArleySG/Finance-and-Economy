
package secure

import javax.crypto.{SecretKey, SecretKeyFactory}
import javax.crypto.spec.{PBEKeySpec, SecretKeySpec}
import java.security.SecureRandom
import java.util.Arrays

object AESKey:
  
  private val keySize = 256
  private val saltSize = 16
  private val iterations = 600000

  private val random = new SecureRandom()

  def generate(): SecretKey =
    val bytes = new Array[Byte](keySize / 8)
    random.nextBytes(bytes)

    try
      new SecretKeySpec(bytes, "AES")
    finally
      Arrays.fill(bytes, 0.toByte)

  def newSalt(): Array[Byte] =
    val salt = new Array[Byte](saltSize)
    random.nextBytes(salt)
    salt

  def derive(
              password: Array[Char],
              salt: Array[Byte]
            ): SecretKey =

    require(password != null && password.nonEmpty, "Password is required.")
    require(salt != null && salt.length >= saltSize, "Invalid salt.")

    val specification = new PBEKeySpec(
      password,
      salt,
      iterations,
      keySize
    )

    try
      val factory = SecretKeyFactory.getInstance(
        "PBKDF2WithHmacSHA256"
      )

      val encoded = factory.generateSecret(specification).getEncoded

      try
        new SecretKeySpec(encoded, "AES")
      finally
        Arrays.fill(encoded, 0.toByte)

    finally
      specification.clearPassword()
