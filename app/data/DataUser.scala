
package data

import sysop.ConfigOP.{output, properties}

import java.nio.charset.StandardCharsets
import java.nio.file.{AtomicMoveNotSupportedException, Files, LinkOption, Path, StandardCopyOption}
import java.nio.file.attribute.PosixFilePermission
import java.security.SecureRandom
import java.util.Base64
import java.util.Properties
import javax.crypto.{Cipher, SecretKeyFactory}
import javax.crypto.spec.{GCMParameterSpec, PBEKeySpec, SecretKeySpec}
import scala.util.control.NonFatal

object DataUser:
  private val keyFile: Path = Path.of("config", "aes-master.properties").toAbsolutePath.normalize()

  private val random = new SecureRandom()

  private val iterations = 600000
  private val keySize = 256
  private val nonceSize = 12
  private val saltSize = 16
  private val tagSize = 128

  private val keyAad = "FinanceAndEconomy-AES-Key-v1"

  @volatile private var dataKey: Array[Byte] = null

  def isUnlocked: Boolean = synchronized {
      dataKey != null
  }

  def createKeyStore(passphrase: Array[Char]): Unit = synchronized {

    validatePassphrase(passphrase)

    if Files.exists(keyFile, LinkOption.NOFOLLOW_LINKS) then
      throw new IllegalStateException("Key store already exists.")

    Files.createDirectories(keyFile.getParent)

    val key = new Array[Byte](32)
    val salt = new Array[Byte](saltSize)
    val nonce = new Array[Byte](nonceSize)

    random.nextBytes(key)
    random.nextBytes(salt)
    random.nextBytes(nonce)

    val derived = deriveKey(passphrase, salt)

    try
      val cipher = Cipher.getInstance("AES/GCM/NoPadding")

      cipher.init(
        Cipher.ENCRYPT_MODE,
        new SecretKeySpec(derived, "AES"),
        new GCMParameterSpec(tagSize, nonce)
      )

      cipher.updateAAD(keyAad.getBytes(StandardCharsets.UTF_8))

      val encryptedKey = cipher.doFinal(key)

      val properties = new Properties()

      properties.setProperty("version", "1")
      properties.setProperty("iterations", iterations.toString)
      properties.setProperty("salt", encode(salt))
      properties.setProperty("nonce", encode(nonce))
      properties.setProperty("key", encode(encryptedKey))

      saveKeyFile(properties)

      dataKey = key.clone()

    catch
      case NonFatal(ex) =>
        java.util.Arrays.fill(key, 0.toByte)
          throw ex

    finally
      java.util.Arrays.fill(derived, 0.toByte)
  }

  def unlock(passphrase: Array[Char]): Unit = synchronized {

    if isUnlocked then return

    validatePassphrase(passphrase)

    if !Files.exists(keyFile) then
      throw new IllegalStateException("AES key store does not exist.")

    val properties = new Properties()

    val input = Files.newInputStream(keyFile)

    try 
      properties.load(input)
    finally 
      input.close()

    if properties.getProperty("version") != "1" then
      throw new SecurityException("Unsupported key store version.")

    val storedIterations =
      properties.getProperty("iterations").toInt

    if storedIterations < 100000 || storedIterations > 2000000 then
      throw new SecurityException("Invalid key derivation settings.")

    val salt = decode(properties.getProperty("salt"))
    val nonce = decode(properties.getProperty("nonce"))
    val encryptedKey = decode(properties.getProperty("key"))

    if salt.length != saltSize ||
      nonce.length != nonceSize ||
      encryptedKey.length != 48 then
      throw new SecurityException("Invalid key store data.")

    val derived = deriveKey(passphrase, salt, storedIterations)

    try
      val cipher = Cipher.getInstance("AES/GCM/NoPadding")

      cipher.init(
        Cipher.DECRYPT_MODE,
        new SecretKeySpec(derived, "AES"),
        new GCMParameterSpec(tagSize, nonce)
      )

      cipher.updateAAD(keyAad.getBytes(StandardCharsets.UTF_8))

      val key = cipher.doFinal(encryptedKey)

      if key.length != 32 then
        throw new SecurityException("Invalid AES-256 key.")

      dataKey = key

    catch
      case _: javax.crypto.AEADBadTagException =>
        throw new SecurityException("Invalid master password or damaged key store.")

    finally
      java.util.Arrays.fill(derived, 0.toByte)
  }

  def encryptText(value: String, context: String): String = synchronized {

    requireUnlocked()

    val nonce = new Array[Byte](nonceSize)
    random.nextBytes(nonce)

    val cipher = Cipher.getInstance("AES/GCM/NoPadding")

    cipher.init(
      Cipher.ENCRYPT_MODE,
      new SecretKeySpec(dataKey, "AES"),
      new GCMParameterSpec(tagSize, nonce)
    )

    cipher.updateAAD(context.getBytes(StandardCharsets.UTF_8))

    val encrypted = cipher.doFinal(
      value.getBytes(StandardCharsets.UTF_8)
    )

    encode(nonce ++ encrypted)
  }

  def decryptText(value: String, context: String): String = synchronized {

    requireUnlocked()

    val bytes = decode(value)

    if bytes.length < nonceSize + 16 then
      throw new SecurityException("Invalid encrypted data.")

    val nonce = bytes.take(nonceSize)
    val encrypted = bytes.drop(nonceSize)

    val cipher = Cipher.getInstance("AES/GCM/NoPadding")

    cipher.init(
      Cipher.DECRYPT_MODE,
      new SecretKeySpec(dataKey, "AES"),
      new GCMParameterSpec(tagSize, nonce)
    )

    cipher.updateAAD(context.getBytes(StandardCharsets.UTF_8))

    new String(
      cipher.doFinal(encrypted),
      StandardCharsets.UTF_8
    )
  }

  def lock(): Unit = synchronized {

    if dataKey != null then
      java.util.Arrays.fill(dataKey, 0.toByte)
    dataKey = null
  }

  private def requireUnlocked(): Unit =
    if dataKey == null then
      throw new IllegalStateException("AES key store is locked.")

  private def validatePassphrase(passphrase: Array[Char]): Unit =
    if passphrase == null || passphrase.length < 12 then
      throw new IllegalArgumentException(
        "Master password must contain at least 12 characters."
      )

  private def deriveKey(
                         passphrase: Array[Char],
                         salt: Array[Byte],
                         count: Int = iterations
                       ): Array[Byte] =

    val spec = new PBEKeySpec(
      passphrase,
      salt,
      count,
      keySize
    )

    try
      SecretKeyFactory
        .getInstance("PBKDF2WithHmacSHA256")
        .generateSecret(spec)
        .getEncoded
    finally
      spec.clearPassword()

  private def saveKeyFile(properties: Properties): Unit =
    val temporary = Files.createTempFile(
      keyFile.getParent,
      "aes-key-",
      ".tmp"
    )

    try
      val output = Files.newOutputStream(temporary)
      
    try 
      properties.store(output, "Finance and Economy protected AES key")
    finally 
      output.close()

    try
      Files.setPosixFilePermissions(
        temporary,
        java.util.Set.of(
          PosixFilePermission.OWNER_READ,
          PosixFilePermission.OWNER_WRITE
        )
      )
    catch
      case _: UnsupportedOperationException => ()

    try
      Files.move(
        temporary,
        keyFile,
        StandardCopyOption.ATOMIC_MOVE
      )
    catch
      case _: AtomicMoveNotSupportedException =>
        Files.move(temporary, keyFile)

    finally
      Files.deleteIfExists(temporary)

  private def encode(bytes: Array[Byte]): String =
    Base64.getEncoder.encodeToString(bytes)

  private def decode(value: String): Array[Byte] =
    if value == null then 
      throw new SecurityException("Missing key store value.")

    try 
      Base64.getDecoder.decode(value)
    catch
      case _: IllegalArgumentException =>
        throw new SecurityException("Invalid key store encoding.")
