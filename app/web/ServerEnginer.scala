
package web

import info.{Analysis, DebT}

import java.io.{DataInputStream, DataOutputStream, EOFException}
import java.net.Socket
import java.nio.charset.StandardCharsets

object ServerManager:
  private val protocolVersion = "FE1"
  private val maxMessageSize = 65536

  private final case class Request(
                                    id: String,
                                    command: String,
                                    payload: String
                                  )

  private final case class Response(
                                     id: String,
                                     status: String,
                                     payload: String
                                   )

  private def receive(input: DataInputStream): Option[String] =
    try
      val size = input.readInt()
      if size <= 0 || size > maxMessageSize then
        throw new IllegalArgumentException(
          "Invalid message size."
        )
      val bytes = new Array[Byte](size)
      input.readFully(bytes)
      Some (new String(bytes, StandardCharsets.UTF_8))
    catch
      case _: EOFException =>
        None

  private def send(
                    output: DataOutputStream,
                    message: String
                  ): Unit =
    val bytes = message.getBytes(StandardCharsets.UTF_8)
    if bytes.length > maxMessageSize then
      throw new IllegalArgumentException(
        "Response exceeds maximum message size."
      )
    output.writeInt(bytes.length)
    output.write(bytes)
    output.flush()

  private def decode(message: String): Request =
    val parts = message.split("\\|", 4)
    if parts.length != 4 || parts(0) != protocolVersion then
      throw new IllegalArgumentException(
        "Invalid communication protocol."
      )
    val id = parts(1)
    val command = parts(2).toUpperCase
    if !id.matches("[a-zA-Z0-9_-]{1,64}") then
      throw new IllegalArgumentException(
        "Invalid request identifier."
      )
    if !command.matches("[A-Z_]{1,32}") then
      throw new IllegalArgumentException(
        "Invalid command."
      )
    Request(id, command, parts(3))

  private def process(request: Request): Response =
    Analysis.benchmark("TCP-" + request.command) {
      request.command match
        case "PING" =>
          Response(request.id, "OK", "PONG")
        case "STATUS" =>
          Response(request.id, "OK", "SERVER_READY")
        case "QUIT" =>
          Response(request.id, "OK", "CONNECTION_CLOSED")
        case "LOGIN" =>
          Response(
            request.id,
            "AUTH_REQUIRED",
            "Authentication service not implemented."
          )
        case "DATA" =>
          Response(
            request.id,
            "AUTH_REQUIRED",
            "Authorized data exchange not available."
          )
        case _ =>
          Response(
            request.id,
            "REJECTED",
            "Unknown command."
          )
    }

  private def encode(response: Response): String =
    s"$protocolVersion|${response.id}|${response.status}|${response.payload}"

  def handle(socket: Socket): Unit =
    val input = new DataInputStream(socket.getInputStream)
    val output = new DataOutputStream(socket.getOutputStream)

    try
      var connected = true
      while connected && !socket.isClosed do
        receive(input) match
          case Some(message) =>
            val response =
              try
                process(decode(message))
              catch 
                case ex: IllegalArgumentException =>
                  DebT.warn(s"Rejected network message: ${ex.getMessage}")
                  Response("unknown", "REJECTED", "Invalid request.")
                  send(output, encode(response))
                  if response.status == "OK" &&
                    response.payload == "CONNECTION_CLOSED" then
                      connected = false
                case none =>
                  connected = false
    finally
      socket.close()
