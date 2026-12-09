
package web

import com.sun.net.httpserver.HttpExchange
import info.{Analysis, DebT}

import java.nio.charset.StandardCharsets
import scala.util.control.NonFatal

object HttpManager:

  private val maxBodySize = 1024 * 1024

  def handle(exchange: HttpExchange): Unit =
    val path = exchange.getRequestURI.getPath
    val method = exchange.getRequestMethod

    try
      Analysis.benchmark(s"HTTP $method $path") {
        route(exchange, method, path)
      }
    catch
      case NonFatal(ex) =>
        DebT.error("HTTP request failed.", ex)
        respond(exchange, 500, "Internal server error.")

  private def route(
                     exchange: HttpExchange,
                     method: String,
                     path: String
                   ): Unit =

    (method, path) match

      case ("GET", "/health") =>
        respond(exchange, 200, "HTTP_SERVICE_READY")

      case ("GET", "/api/status") =>
        val tcp = ServerEnginer.isRunning
        respond(exchange, 200, s"HTTP=READY; TCP=$tcp")

      case ("POST", "/api/login") =>
        respond(exchange, 501, "Authentication service not implemented.")

      case ("GET", "/api/messages") =>
        respond(exchange, 501, "Message storage service not implemented.")

      case ("POST", "/api/messages") =>
        val body = readBody(exchange)
        if body.isEmpty then
          respond(exchange, 400, "Empty message.")
        else
          respond(exchange, 501, "Message storage service not implemented.")

      case ("GET", "/ws") =>
        exchange.getResponseHeaders.set("Upgrade", "websocket")
        respond(exchange, 426, "WebSocket service not implemented.")

      case _ =>
        respond(exchange, 404, "Route not found.")

  private def readBody(exchange: HttpExchange): String =
    val input = exchange.getRequestBody
    try
      val bytes = input.readNBytes(maxBodySize + 1)

      if bytes.length > maxBodySize then
        throw new IllegalArgumentException("Request body is too large.")

      new String(bytes, StandardCharsets.UTF_8)
    finally input.close()

  private def respond(
                       exchange: HttpExchange,
                       status: Int,
                       message: String
                     ): Unit =

    val bytes = message.getBytes(StandardCharsets.UTF_8)
    val headers = exchange.getResponseHeaders

    headers.set("Content-Type", "text/plain; charset=UTF-8")
    headers.set("Cache-Control", "no-store")
    headers.set("X-Content-Type-Options", "nosniff")

    exchange.sendResponseHeaders(status, bytes.length)

    val output = exchange.getResponseBody
    try output.write(bytes)
    finally
      output.close()
      exchange.close()
