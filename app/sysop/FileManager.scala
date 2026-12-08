
package sysop

import info.{Analysis, DebT}

import java.nio.file.{Files, Path, StandardOpenOption}
import java.nio.charset.StandardCharsets
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

object FileManager:

  private val root: Path = Path.of(".").toAbsolutePath.normalize()

  private val ignoredDirectories = Set(".git", ".idea", "target", "out")

  final case class ProjectEntry(
                                 path: String,
                                 kind: String,
                                 size: Long
                               )

  private val directories = Map(
    "app" -> root.resolve("app"),
    "config" -> root.resolve("config"),
    "resources" -> root.resolve("resources"),
    "logs" -> root.resolve("logs"),
    "lib" -> root.resolve("lib"),
    "database" -> root.resolve("database")
  )

  private var projectMap = Vector.empty[ProjectEntry]

  private def resolve(relativePath: String): Path =
    val path = root.resolve(relativePath).normalize()

    if !path.startsWith(root) then
      throw new SecurityException("Invalid project path.")

    path

    def projectRoot: Path = root

    def directory(name: String): Path =
      directories.getOrElse(
        name,
        throw new IllegalArgumentException(
          s"Unknown project directory: $name"
        )
      )

    def appProperties: Path = directory("config").resolve("app.properties")

    def resourceDirectory: Path =
      val standard = directory("resources")
      val legacy = root.resolve("resourses")

      if Files.isDirectory(standard) then standard
      else if Files.isDirectory(legacy) then legacy
      else standard

    def logDirectory: Path = directory("logs")

    def databaseDirectory: Path = directory("database")

    def initialize(): Unit =
      try
        List("app", "config", "resources", "logs", "lib")
          .foreach(name => Files.createDirectories(directory(name)))

        DebT.info("FileManager initialized.")

        inspect()

      catch
        case NonFatal(ex) =>
          DebT.error("FileManager initialization failed.", ex)
          throw ex

  def inspect(): Vector[ProjectEntry] =
    try
      val entries = Using.resource(Files.walk(root)) { stream =>
        stream.iterator().asScala
          .filterNot(_ == root)
          .filterNot { path =>
            root.relativize(path).iterator().asScala
              .exists(part => ignoredDirectories.contains(part.toString))
          }
          .map { path =>
            val relative = root.relativize(path).toString
            val isDirectory = Files.isDirectory(path)

            val size =
              if isDirectory then 0L
              else Files.size(path)

            ProjectEntry(
              relative,
              if isDirectory then "DIRECTORY" else "FILE",
              size
            )
          }
        .toVector
        .sortBy(_.path)
      }

      projectMap = entries

      val directoryCount = entries.count(_.kind == "DIRECTORY")

      val fileCount = entries.count(_.kind == "FILE")

      DebT.info(
        s"Filesystem inspected: $directoryCount directories, $fileCount files."
      )

      Analysis.recordFilesystem(
        entries.size,
        directoryCount,
        fileCount,
        entries.map(entry =>
          s"${entry.kind}: ${entry.path} (${entry.size} bytes)"
        ).mkString("\n")
      )
      entries

    catch
      case NonFatal(ex) =>
        DebT.error("Filesystem inspection failed.", ex)
        throw ex

  def mapping: Vector[ProjectEntry] = projectMap

  def exists(relativePath: String): Boolean = Files.exists(resolve(relativePath))

  def readText(relativePath: String): String =
    val path = resolve(relativePath)

    Files.readString(path, StandardCharsets.UTF_8)

  def writeText(relativePath: String, content: String): Unit =
    val path = resolve(relativePath)

    Files.createDirectories(path.getParent)

    Files.writeString(
      path,
      content,
      StandardCharsets.UTF_8,
      StandardOpenOption.CREATE,
      StandardOpenOption.TRUNCATE_EXISTING
    )

    DebT.info(s"File written: $relativePath")

  def listFiles(relativePath: String): Vector[Path] =
    val path = resolve(relativePath)

    if !Files.isDirectory(path) then
      Vector.empty
    else
      Using.resource(Files.list(path)) { stream =>
        stream.iterator().asScala.toVector
      }

  def refresh(): Vector[ProjectEntry] =
    inspect()

