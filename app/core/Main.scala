
package core

import sysop.{ConfigOP, FileOP}
import data.{DataManager, DataUser}
import web.{ServerEnginer, HttpService}
import graphic.FrameUI
import info.{Analysis, DebT}

import scala.util.control.NonFatal

object Main:

  def main(args: Array[String]): Unit =

    try
      ConfigOP.initialize()

      DataManager.initialize()

      val settings = ConfigOP.config.server

      ServerEnginer.start()

      HttpService.start(
        settings.host,
        6007
      )

      FrameUI.start()

      DebT.info("Finance and Economy started.")

    catch
      case NonFatal(ex) =>
        DebT.error("Application startup failed.", ex)
        shutdown()

  private def shutdown(): Unit =

    try
      HttpService.stop()
      ServerEnginer.stop()

      DataUser.lock()

      ConfigOP.shutdown()

    catch
      case NonFatal(ex) =>
        DebT.error("Application shutdown failed.", ex)
