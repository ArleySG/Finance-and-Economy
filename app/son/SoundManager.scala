
package son

object SoundManager:

  def play(resourcePath: String): String =
    AudioManager.play(resourcePath)

  def stop(soundId: String): Unit =
    AudioManager.stop(soundId)

  def stopAll(): Unit =
    AudioManager.stopAll()

  def shutdown(): Unit =
    AudioManager.shutdown()
