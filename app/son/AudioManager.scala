
package son

import info.{Analysis, DebT}

import javax.sound.sampled.{
  AudioSystem,
  Clip,
  LineEvent
}
import java.nio.file.Path
import java.util.UUID
import java.util.concurrent.{
  ArrayBlockingQueue,
  RejectedExecutionException,
  ThreadFactory,
  ThreadPoolExecutor,
  TimeUnit
}
import scala.collection.mutable
import scala.util.control.NonFatal

object AudioManager:

  private val lock = new Object

  private val active = mutable.Map.empty[String, Clip]
  private val pending = mutable.Set.empty[String]

  private var generation = 0L
  private var closed = false

  private val executor = new ThreadPoolExecutor(
    2,
    2,
    0L,
    TimeUnit.MILLISECONDS,
    new ArrayBlockingQueue[Runnable](32),
    new ThreadFactory:
      override def newThread(task: Runnable): Thread =
        val thread = new Thread(task, "Finance-Sound-Worker")
        thread.setDaemon(true)
        thread,
  new ThreadPoolExecutor.AbortPolicy()
  )

  def play(resourcePath: String): String =

    val id = UUID.randomUUID().toString

    val ticket = lock.synchronized {
      if closed then
        DebT.warn("Sound service is closed.")
        return id

      pending += id
      generation
    }

    try
      executor.execute(() =>
        Analysis.benchmark("SOUND_OPEN") {
          loadAndPlay(id, resourcePath, ticket)
        }
      )
    catch
      case _: RejectedExecutionException =>
        lock.synchronized {
          pending -= id
        }
        DebT.warn("Sound queue is full.")

    id

  private def loadAndPlay(
                           id: String,
                           resourcePath: String,
                           ticket: Long
                         ): Unit =

    val allowed = lock.synchronized {
      pending.contains(id) && generation == ticket && !closed
    }

    if !allowed then return

    var clip: Clip = null

    try
      val path = Path.of(resourcePath).toAbsolutePath.normalize()

      val stream = AudioSystem.getAudioInputStream(path.toFile)

      try
        clip = AudioSystem.getClip()
        clip.open(stream)
      finally
        stream.close()

      val sound = clip

      val accepted = lock.synchronized {

        if !pending.remove(id) || generation != ticket || closed then
          false
        else
          active.put(id, sound)

          sound.addLineListener(event =>
            if event.getType == LineEvent.Type.STOP then
              finish(id, sound)
          )

          sound.start()
          true
      }

      if !accepted then
        sound.close()
      else
        DebT.debug(s"Sound started: $id")

    catch
      case NonFatal(ex) =>
        if clip != null then
          closeClip(clip)

        lock.synchronized {
          pending -= id
        }

        DebT.error(s"Sound playback failed: $resourcePath", ex)

  private def finish(id: String, clip: Clip): Unit =

    val shouldClose = lock.synchronized {
      active.get(id) match
        case Some(current) if current eq clip =>
          active.remove(id)
          true

        case _ => false
    }

    if shouldClose then
      closeClip(clip)
      DebT.debug(s"Sound finished: $id")

  def stop(soundId: String): Unit =

    val clip = lock.synchronized {
      pending -= soundId
      active.remove(soundId)
    }

    clip.foreach(closeClip)

  def stopAll(): Unit =

    val clips = lock.synchronized {
      generation += 1
      pending.clear()

      val current = active.values.toList
      active.clear()
      current
    }

    clips.foreach(closeClip)

    DebT.info("All sound effects stopped.")

  def shutdown(): Unit =

    stopAll()

    lock.synchronized {
      closed = true
    }

    executor.shutdownNow()

    DebT.info("Sound service closed.")

  private def closeClip(clip: Clip): Unit =
    try
      if clip.isOpen then clip.close()
    catch
      case NonFatal(ex) =>
        DebT.error("Failed to dispose sound resource.", ex)
