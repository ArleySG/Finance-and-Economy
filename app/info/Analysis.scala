
package info

import info.DebT

import java.nio.file.{Files, Path, StandardOpenOption}
import java.nio.charset.StandardCharsets
import java.time.OffsetDateTime
import java.time.format.DateTimeFormatter
import scala.collection.mutable
import scala.util.control.NonFatal

object Analysis:

  private val logPath = Path.of("logs", "health.log")
  private val debugPath = Path.of("logs", "debug.log")

  private val lock = new Object()

  private val formatter =
    DateTimeFormatter.ISO_OFFSET_DATE_TIME

  private final case class ServiceStats(
                                         var executions: Long = 0,
                                         var successes: Long = 0,
                                         var failures: Long = 0,
                                         var totalTime: Long = 0,
                                         var maxTime: Long = 0
                                       )

  private val services =
    mutable.LinkedHashMap.empty[String, ServiceStats]

  private def timestamp: String =
    OffsetDateTime.now().format(formatter)

  private def write(level: String, message: String): Unit =
    lock.synchronized {
      Files.createDirectories(logPath.getParent)

      val entry =
        s"[$timestamp] [$level] $message${System.lineSeparator()}"

      Files.writeString(
        logPath,
        entry,
        StandardCharsets.UTF_8,
        StandardOpenOption.CREATE,
        StandardOpenOption.APPEND
      )
    }

  def benchmark[A](service: String)(operation: => A): A =
    val start = System.nanoTime()

    try
      val result = operation
      val elapsed = System.nanoTime() - start

      lock.synchronized {
        val stats =
          services.getOrElseUpdate(service, ServiceStats())

        stats.executions += 1
        stats.successes += 1
        stats.totalTime += elapsed
        stats.maxTime = math.max(stats.maxTime, elapsed)
      }

      DebT.info(s"$service completed successfully.")
      write("INFO", s"Service: $service | Time: ${elapsed / 1e6} ms")

      result

    catch
      case NonFatal(ex) =>
        val elapsed = System.nanoTime() - start

        lock.synchronized {
          val stats =
            services.getOrElseUpdate(service, ServiceStats())

          stats.executions += 1
          stats.failures += 1
          stats.totalTime += elapsed
          stats.maxTime = math.max(stats.maxTime, elapsed)
        }

        DebT.error(s"$service failed.", ex)
        write("ERROR", s"Service: $service | ${ex.getMessage}")

        throw ex

  def inspectLogs(): Unit =
    if !Files.exists(debugPath) then
      write("WARN", "Debug log not found.")
    else
      val lines =
        Files.readAllLines(debugPath, StandardCharsets.UTF_8)

      val errors = lines.toArray.count(_.toString.contains("[ERROR]"))
      val warnings = lines.toArray.count(_.toString.contains("[WARN]"))
      val fatal = lines.toArray.count(_.toString.contains("[FATAL]"))
      val total = lines.size()

      write("INFO", "========== SYSTEM INSPECTION ==========")
      write("INFO", s"Total records: $total")
      write("INFO", s"Errors: $errors")
      write("WARN", s"Warnings: $warnings")
      write("FATAL", s"Critical events: $fatal")

      if errors > 0 || fatal > 0 then
        write("ERROR", "System inspection detected problems.")
      else if warnings > 0 then
        write("WARN", "System inspection detected warnings.")
      else
        write("INFO", "No registered warnings or errors.")

  def reportBenchmark(): Unit =
    lock.synchronized {
      write("INFO", "========== BENCHMARK REPORT ==========")

      write(
        "INFO",
        f"${"SERVICE"}%-22s | ${"EXEC"}%-6s | ${"OK"}%-6s | ${"FAIL"}%-6s | ${"AVG MS"}%-12s | MAX MS"
      )

      services.foreach { case (name, stats) =>
        val average =
          if stats.executions == 0 then 0.0
          else stats.totalTime.toDouble / stats.executions / 1e6

        val maximum = stats.maxTime.toDouble / 1e6

        write(
          "INFO",
          f"$name%-22s | ${stats.executions}%-6d | ${stats.successes}%-6d | ${stats.failures}%-6d | $average%-12.3f | $maximum%.3f"
        )
      }
    }

  def reportBug(message: String, details: String = ""): Unit =
    write("BUG", s"Report: $message | Details: $details")
    DebT.warn(s"Bug report registered: $message")

  def serviceStatus(service: String): Unit =
    lock.synchronized {
      services.get(service) match
        case Some(stats) =>
          write(
            "INFO",
            s"$service | Executions: ${stats.executions} | Success: ${stats.successes} | Failures: ${stats.failures}"
          )

        case None =>
          write("WARN", s"No monitoring data for $service.")
    }

  def initialize(): Unit =
    write("INFO", "System analysis initialized.")
