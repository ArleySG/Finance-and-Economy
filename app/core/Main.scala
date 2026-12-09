
package core

import sysop.{ConfigOP, FileOP}
import info.{Analysis, DebT}
import web.{HttpService, ServerEnginer}
import graphic.FrameUI

import scala.util.control.NonFatal

object Main:

  def main(args: Array[String]): Unit =

    try
      ConfigOP.initialize()

      Analysis.initialize()

      DebT.info("Finance and Economy starting.")

      ServerEnginer.start()

      val settings = ConfigOP.config.server

      HttpService.start(
        settings.host,
        6007
      )

      FrameUI.start()

      DebT.info("Application started successfully.")

    catch
      case NonFatal(ex) =>
        DebT.fatal("Application startup failed.")
        DebT.error("Startup exception.", ex)

        shutdownServices()

  private def shutdownServices(): Unit =

    try
      HttpService.stop()
      ServerEnginer.stop()

      ConfigOP.shutdown()

    catch
      case NonFatal(ex) =>
        DebT.error("Service shutdown failed.", ex)
