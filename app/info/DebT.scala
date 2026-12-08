
package info

import java.io.{PrintWriter, StringWriter}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardOpenOption}
import java.time.OffsetDateTime
import java.time.format.DateTimeFormatter

object DebT:
  private enum Level(val label: String):
    case DEBUG extends Level("DEBUG")
    case INFO  extends Level("INFO")
    case WARN  extends Level("WARN")
    case ERROR extends Level("ERROR")
    case FATAL extends Level("FATAL")

  private val logPath: Path = Path.of("logs", "debug.log")

  private val lock = new Object()

  private val formatter = DateTimeFormatter.ISO_OFFSET_DATE_TIME

  private def write(level: Level, message: String): Unit =
    lock.synchronized {
      try
        Files.createDirectories(logPath.getParent)

        val timestamp = OffsetDateTime.now().format(formatter)

        val entry = s"[$timestamp] [${level.label}] $message${System.lineSeparator()}"

        Files.writeString(
          logPath,
          entry,
          StandardCharsets.UTF_8,
          StandardOpenOption.CREATE,
          StandardOpenOption.APPEND
      ) 
      catch
        case _: SecurityException => 
          throw new IllegalStateException("Debug access denied.") 
      
        case ex: Exception => 
          throw new IllegalStateException("Debug writing failed.", ex)
          
    }

  def debug(message: String): Unit =
    write(Level.DEBUG, message)

  def info(message: String): Unit =
    write(Level.INFO, message)

  def warn(message: String): Unit =
    write(Level.WARN, message)

  def error(message: String): Unit =
    write(Level.ERROR, message)

  def fatal(message: String): Unit =
    write(Level.FATAL, message)

  def error(message: String, cause: Throwable): Unit =
    val details = Option(cause).fold(message) { ex =>
      val trace = new StringWriter()
      ex.printStackTrace(new PrintWriter(trace))
      s"$message\n${trace.toString}"
    }

    write(Level.ERROR, details)

    import java.io.{PrintWriter, StringWriter}
