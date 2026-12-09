
package sysop

import info.DebT

import java.io.{StringReader, StringWriter}
import java.util.Properties

import java.util.concurrent.{
  Callable,
  Future,
  LinkedBlockingQueue,
  ThreadFactory,
  ThreadPoolExecutor,
  TimeUnit
}

import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

object ConfigOP:

  final case class AppSettings(
                                name: String,
                                version: String,
                                language: String
                              )

  final case class WindowSettings(
                                   width: Int,
                                   height: Int,
                                   resizable: Boolean
                                 )

  final case class ServerSettings(
                                   host: String,
                                   port: Int
                                 )

  final case class RuntimeSettings(
                                    javaSdk: String,
                                    scalaSdk: String
                                  )

  final case class AppConfig(
                              app: AppSettings,
                              window: WindowSettings,
                              server: ServerSettings,
                              runtime: RuntimeSettings
                            )

  private val defaults =
    """app.name=Finance and Economy
      |app.version=1.0.1
      |app.language=English
      |
      |window.width=1280
      |window.height=720
      |window.resizable=false
      |
      |server.host=127.0.0.1
      |server.port=6006
      |
      |java.sdk=26.0.1
      |scala.sdk=3.10.1
      |""".stripMargin

  @volatile private var current: Option[AppConfig] =
    None

  private var debugExecutor: ThreadPoolExecutor = _
  private var analysisExecutor: ThreadPoolExecutor = _
  private var webExecutor: ThreadPoolExecutor = _

  private def createExecutor(name: String): ThreadPoolExecutor =

    val factory = new ThreadFactory:
      override def newThread(task: Runnable): Thread =
        val thread = new Thread(task, s"Finance-$name")
        thread.setDaemon(true)
        thread

    new ThreadPoolExecutor(
      1,
      1,
      0L,
      TimeUnit.MILLISECONDS,
      new LinkedBlockingQueue[Runnable](),
      factory
    )

  private def loadProperties(): Properties =

    val path = FileOP.appProperties

    if !FileOP.exists("config/app.properties") then
      FileOP.writeText("config/app.properties", defaults)

    val properties = new Properties()

    val content = FileOP.readText("config/app.properties")
    properties.load(new StringReader(content))

    val defaultProperties = new Properties()
    defaultProperties.load(new StringReader(defaults))

    val missing =
      defaultProperties.stringPropertyNames().asScala
        .filterNot(properties.containsKey)

    if missing.nonEmpty then
      missing.foreach { key =>
        properties.setProperty(
          key,
          defaultProperties.getProperty(key)
        )
      }

      val output = new StringWriter()
      properties.store(output, "Finance and Economy Configuration")

      FileOP.writeText(
        path.toString,
        output.toString
      )

    properties

  private def prepare(properties: Properties): AppConfig =

    def required(key: String): String =
      Option(properties.getProperty(key))
        .map(_.trim)
        .filter(_.nonEmpty)
        .getOrElse(
          throw new IllegalArgumentException(
            s"Missing configuration: $key"
          )
        )

    def integer(key: String): Int =
      val value =
        try required(key).toInt
        catch
          case _: NumberFormatException =>
            throw new IllegalArgumentException(
              s"Invalid numeric configuration: $key"
            )

      if value <= 0 then
        throw new IllegalArgumentException(
          s"Invalid numeric configuration: $key"
        )

      value

    def boolean(key: String): Boolean =
      required(key).toLowerCase match
        case "true" => true
        case "false" => false
        case _ =>
          throw new IllegalArgumentException(
            s"Invalid boolean configuration: $key"
          )

    val port = integer("server.port")

    if port > 65535 then
      throw new IllegalArgumentException(
        "Server port must be between 1 and 65535."
      )

    AppConfig(
      AppSettings(
        required("app.name"),
        required("app.version"),
        required("app.language")
      ),
      WindowSettings(
        integer("window.width"),
        integer("window.height"),
        boolean("window.resizable")
      ),
      ServerSettings(
        required("server.host"),
        port
      ),
      RuntimeSettings(
        required("java.sdk"),
        required("scala.sdk")
      )
    )

  def initialize(): AppConfig = synchronized {

    current match
      case Some(config) => config

      case None =>
        FileOP.initialize()

        try
          val properties = loadProperties()
          val config = prepare(properties)

          debugExecutor = createExecutor("Debug")
          analysisExecutor = createExecutor("Analysis")
          webExecutor = createExecutor("Web")

          current = Some(config)

          DebT.info("ConfigOP initialized.")

          config

        catch
          case NonFatal(ex) =>
            shutdownExecutors()
            DebT.error("ConfigOP initialization failed.", ex)
            throw ex
  }

  def config: AppConfig =
    current.getOrElse(
      throw new IllegalStateException(
        "ConfigOP has not been initialized."
      )
    )

  def submitDebug[A](task: => A): Future[A] =
    submit(debugExecutor, task)

  def submitAnalysis[A](task: => A): Future[A] =
    submit(analysisExecutor, task)

  def submitWeb[A](task: => A): Future[A] =
    submit(webExecutor, task)

  private def submit[A](
                         executor: ThreadPoolExecutor,
                         task: => A
                       ): Future[A] =

    if executor == null || executor.isShutdown then
      throw new IllegalStateException(
        "Service executor is unavailable."
      )

    executor.submit(new Callable[A]:
      override def call(): A =
        try task
        catch
          case NonFatal(ex) =>
            DebT.error("Background task failed.", ex)
            throw ex
    )

  private def shutdownExecutors(): Unit =

    val executors = List(
      debugExecutor,
      analysisExecutor,
      webExecutor
    ).filter(_ != null)

    executors.foreach(_.shutdown())

    executors.foreach { executor =>
      if !executor.awaitTermination(5, TimeUnit.SECONDS) then
        executor.shutdownNow()
    }

    debugExecutor = null
    analysisExecutor = null
    webExecutor = null

  def shutdown(): Unit = synchronized {

    shutdownExecutors()

    current = None

    DebT.info("ConfigOP stopped.")
  }
