
package web

import com.sun.net.httpserver.HttpServer
import info.DebT
import java.net.{InetAddress, InetSocketAddress}
import java.util.concurrent.{
  ArrayBlockingQueue,
  ThreadFactory,
  ThreadPoolExecutor,
  TimeUnit
}
import scala.util.control.NonFatal

object HttpService:

  private val workerCount = 4
  private val maxQueuedRequests = 64

  @volatile private var running = false

  private var server: HttpServer = _
  private var executor: ThreadPoolExecutor = _

  private def createWorkers(): ThreadPoolExecutor =

    val factory = new ThreadFactory:
      override def newThread(task: Runnable): Thread =
        val thread = new Thread(task, "Finance-HTTP-Worker")
        thread.setDaemon(true)
        thread

    new ThreadPoolExecutor(
      workerCount,
      workerCount,
      0L,
      TimeUnit.MILLISECONDS,
      new ArrayBlockingQueue[Runnable](maxQueuedRequests),
      factory,
      new ThreadPoolExecutor.AbortPolicy()
    )

  def start(host: String, port: Int): Unit = synchronized {

    if running then
      DebT.warn("HTTP service is already running.")
      return

    val address = InetAddress.getByName(host)

    if !address.isLoopbackAddress then
      throw new SecurityException(
        "HTTP service must use loopback until HTTPS is configured."
      )

    var newExecutor: ThreadPoolExecutor = null
    var newServer: HttpServer = null

    try
      newExecutor = createWorkers()

      newServer = HttpServer.create(
        new InetSocketAddress(address, port),
        maxQueuedRequests
      )

      newServer.setExecutor(newExecutor)
      newServer.createContext("/", exchange => HttpManager.handle(exchange))

      newServer.start()

      executor = newExecutor
      server = newServer
      running = true

      DebT.info(s"HTTP service started: $host:$port")

    catch
      case NonFatal(ex) =>
        if newServer != null then newServer.stop(0)
        if newExecutor != null then newExecutor.shutdownNow()

        DebT.error("HTTP service startup failed.", ex)
        throw ex
  }

  def stop(): Unit = synchronized {

    if !running then return

    running = false

    if server != null then
      server.stop(1)

    if executor != null then
      executor.shutdown()

      if !executor.awaitTermination(5, TimeUnit.SECONDS) then
        executor.shutdownNow()

    server = null
    executor = null

    DebT.info("HTTP service stopped.")
  }

  def isRunning: Boolean = running

  def localAddress: String =
    if !running then ""
    else
      val address = server.getAddress
      s"${address.getAddress.getHostAddress}:${address.getPort}"
