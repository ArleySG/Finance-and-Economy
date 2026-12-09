
package web

import sysop.ConfigOP

import info.DebT

import java.net.{
  InetAddress,
  InetSocketAddress,
  ServerSocket,
  Socket,
  SocketException
}

import java.util.concurrent.{
  ArrayBlockingQueue,
  Future,
  ThreadFactory,
  ThreadPoolExecutor,
  TimeUnit
}

import scala.util.control.NonFatal

object ServerEnginer:

  private val maxConnections = 32
  private val workerCount = 2

  @volatile private var running = false

  private var serverSocket: ServerSocket = _
  private var serverFuture: Future[Unit] = _
  private var clientExecutor: ThreadPoolExecutor = _

  private def createWorkers(): ThreadPoolExecutor =
    val factory = new ThreadFactory:
      override def newThread(task: Runnable): Thread =
        val thread = new Thread(task, "Finance-TCP-Client")
        thread.setDaemon(true)
        thread

    new ThreadPoolExecutor(
      workerCount,
      workerCount,
      0L,
      TimeUnit.MILLISECONDS,
      new ArrayBlockingQueue[Runnable](maxConnections),
      factory,
      new ThreadPoolExecutor.AbortPolicy()
    )

  def start(): Unit = synchronized {
    if running then
      DebT.warn("TCP server is already running.")
      return

    val settings = ConfigOP.config.server

    val address = InetAddress.getByName(settings.host)

    if !address.isLoopbackAddress then
      throw new SecurityException(
        "Remote binding requires a protected TLS server."
      )

    val socket = new ServerSocket()

    try
      socket.setReuseAddress(true)

      socket.bind(
        new InetSocketAddress(address, settings.port),
        maxConnections
      )

      serverSocket = socket
      clientExecutor = createWorkers()
      running = true

      serverFuture = ConfigOP.submitWeb {
        acceptConnections(socket)
      }

      DebT.info(
        s"TCP server started: ${settings.host}:${settings.port}"
      )

    catch
      case NonFatal(ex) =>
        running = false
        socket.close()

        if clientExecutor != null then
          clientExecutor.shutdownNow()

        clientExecutor = null
        serverSocket = null

        DebT.error("TCP server startup failed.", ex)
        throw ex
  }

  private def acceptConnections(server: ServerSocket): Unit =
    try
      while running && !server.isClosed do
        val client = server.accept()

        try
          clientExecutor.execute(() => handleClient(client))

        catch
          case _: java.util.concurrent.RejectedExecutionException =>
            DebT.warn("TCP connection limit reached.")
            client.close()

    catch
      case _: SocketException if !running =>
        ()

      case NonFatal(ex) =>
        DebT.error("TCP server encountered an error.", ex)

  private def handleClient(client: Socket): Unit =
    try
      client.setSoTimeout(30000)

      DebT.info(
        s"TCP client connected: ${client.getRemoteSocketAddress}"
      )

      ServerManager.handle(client)

    catch
      case NonFatal(ex) =>
        DebT.error("TCP client communication failed.", ex)

    finally
      if !client.isClosed then
        client.close()

  def stop(): Unit = synchronized {
    if !running then return

    running = false

    if serverSocket != null then
      serverSocket.close()

    if serverFuture != null then
      serverFuture.cancel(true)

    if clientExecutor != null then
      clientExecutor.shutdown()

      if !clientExecutor.awaitTermination(5, TimeUnit.SECONDS) then
        clientExecutor.shutdownNow()

    serverSocket = null
    serverFuture = null
    clientExecutor = null

    DebT.info("TCP server stopped.")
  }

  def isRunning: Boolean =
    running

  def localAddress: String =
    if !running then ""
    else
      s"${serverSocket.getInetAddress.getHostAddress}:${serverSocket.getLocalPort}"

