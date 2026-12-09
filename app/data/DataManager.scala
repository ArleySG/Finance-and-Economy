
package data

import sysop.FileOP
import info.{Analysis, DebT}

import java.nio.file.Files
import java.sql.{Connection, DriverManager, PreparedStatement, ResultSet}
import java.time.Instant
import java.util.UUID

import scala.collection.mutable.ListBuffer
import scala.util.control.NonFatal

object DataManager:

  private val databaseFile =
    FileOP.databaseDirectory.resolve("storage.sqlite")

  private val databaseUrl =
    s"jdbc:sqlite:$databaseFile"

  final case class StoredRecord(
                                 id: String,
                                 owner: String,
                                 category: String,
                                 content: String,
                                 createdAt: String
                               )

  @volatile private var initialized = false

  def initialize(): Unit = synchronized {

    if initialized then return

    try
      Files.createDirectories(databaseFile.getParent)

      Class.forName("org.sqlite.JDBC")

      withConnection { connection =>

        val statement = connection.createStatement()

        try
          statement.execute("PRAGMA journal_mode=WAL")
          statement.execute("PRAGMA synchronous=FULL")

          statement.execute(
            """
              CREATE TABLE IF NOT EXISTS user_profile (
                username TEXT PRIMARY KEY,
                display_name_enc TEXT NOT NULL,
                updated_at TEXT NOT NULL
              )
            """
          )

          statement.execute(
            """
              CREATE TABLE IF NOT EXISTS secure_records (
                id TEXT PRIMARY KEY,
                owner TEXT NOT NULL,
                category TEXT NOT NULL,
                payload_enc TEXT NOT NULL,
                created_at TEXT NOT NULL
              )
            """
          )

          statement.execute(
            """
              CREATE INDEX IF NOT EXISTS idx_records_owner
              ON secure_records(owner)
            """
          )

        finally
          statement.close()
      }

      initialized = true
      DebT.info("SQLite database initialized.")

    catch
      case NonFatal(ex) =>
        DebT.error("Database initialization failed.", ex)
        throw ex
  }

  def saveUserProfile(
                       username: String,
                       displayName: String
                     ): Unit =

    validateUsername(username)

    val encrypted = DataUser.encryptText(
      displayName,
      s"user:$username:display"
    )

    withConnection { connection =>

      val sql =
        """
          INSERT INTO user_profile (
            username,
            display_name_enc,
            updated_at
          )
          VALUES (?, ?, ?)
          ON CONFLICT(username) DO UPDATE SET
            display_name_enc = excluded.display_name_enc,
            updated_at = excluded.updated_at
        """

      val statement = connection.prepareStatement(sql)

      try
        statement.setString(1, username)
        statement.setString(2, encrypted)
        statement.setString(3, Instant.now().toString)
        statement.executeUpdate()
      finally
        statement.close()
    }

    DebT.info("User profile saved.")

  def loadUserProfile(username: String): Option[String] =

    validateUsername(username)

    withConnection { connection =>

      val statement = connection.prepareStatement(
        "SELECT display_name_enc FROM user_profile WHERE username = ?"
      )

      try
        statement.setString(1, username)

        val result = statement.executeQuery()

        try
          if result.next() then
            Some(
              DataUser.decryptText(
                result.getString("display_name_enc"),
                s"user:$username:display"
              )
            )
          else None
        finally
          result.close()

      finally
        statement.close()
    }

  def saveRecord(
                  owner: String,
                  category: String,
                  content: String
                ): String =

    validateUsername(owner)

    require(category.nonEmpty, "Record category cannot be empty.")

    val id = UUID.randomUUID().toString

    val encrypted = DataUser.encryptText(
      content,
      s"record:$id:$owner:$category"
    )

    val createdAt = Instant.now().toString

    withConnection { connection =>

      val statement = connection.prepareStatement(
        """
          INSERT INTO secure_records (
            id,
            owner,
            category,
            payload_enc,
            created_at
          )
          VALUES (?, ?, ?, ?, ?)
        """
      )

      try
        statement.setString(1, id)
        statement.setString(2, owner)
        statement.setString(3, category)
        statement.setString(4, encrypted)
        statement.setString(5, createdAt)

        statement.executeUpdate()
      finally
        statement.close()
    }

    DebT.info("Encrypted database record saved.")

    id

  def loadRecords(owner: String): List[StoredRecord] =

    validateUsername(owner)

    withConnection { connection =>

      val statement = connection.prepareStatement(
        """
          SELECT id, owner, category, payload_enc, created_at
          FROM secure_records
          WHERE owner = ?
          ORDER BY created_at DESC
        """
      )

      try
        statement.setString(1, owner)

        val result = statement.executeQuery()
        val records = ListBuffer.empty[StoredRecord]

        try
          while result.next() do

            val id = result.getString("id")
            val recordOwner = result.getString("owner")
            val category = result.getString("category")

            val content = DataUser.decryptText(
              result.getString("payload_enc"),
              s"record:$id:$recordOwner:$category"
            )

            records += StoredRecord(
              id,
              recordOwner,
              category,
              content,
              result.getString("created_at")
            )

        finally
          result.close()

        records.toList

      finally
        statement.close()
    }

  def deleteRecord(id: String, owner: String): Boolean =

    validateUsername(owner)

    withConnection { connection =>

      val statement = connection.prepareStatement(
        "DELETE FROM secure_records WHERE id = ? AND owner = ?"
      )

      try
        statement.setString(1, id)
        statement.setString(2, owner)

        statement.executeUpdate() > 0
      finally
        statement.close()
    }

  def databasePath: String =
    databaseFile.toAbsolutePath.toString

  private def validateUsername(username: String): Unit =
    require(
      username != null &&
        username.matches("[a-zA-Z0-9_.-]{1,64}"),
      "Invalid username."
    )

  private def withConnection[A](
                                 operation: Connection => A
                               ): A =

    if !initialized && !databaseFile.toFile.exists() then
      throw new IllegalStateException(
        "Database is not initialized."
      )

    Analysis.benchmark("DATABASE_OPERATION") {

      val connection = DriverManager.getConnection(databaseUrl)

      try
        val statement = connection.createStatement()

        try
          statement.execute("PRAGMA foreign_keys=ON")
          statement.execute("PRAGMA busy_timeout=5000")
        finally
          statement.close()

        operation(connection)

      catch
        case NonFatal(ex) =>
          DebT.error("Database operation failed.", ex)
          throw ex

      finally
        connection.close()
    }
