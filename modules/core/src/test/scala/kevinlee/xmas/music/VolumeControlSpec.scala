package kevinlee.xmas.music

import hedgehog.*
import hedgehog.runner.*

object VolumeControlSpec extends Properties {

  override def tests: List[Test] = List(
    example("each browser on an iPhone or iPad has only a mute button", ios),
    example("other devices have a volume bar and a mute button, also with a touch screen", others),
  )

  private val Mac: String = "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/605.1.15 "

  def ios: Result = Result.all(
    List(
      "Mozilla/5.0 (iPhone; CPU iPhone OS 18_7 like Mac OS X) AppleWebKit/605.1.15 Version/26.0 Mobile/15E148 Safari/604.1",
      "Mozilla/5.0 (iPhone; CPU iPhone OS 18_7 like Mac OS X) AppleWebKit/605.1.15 CriOS/143.0 Mobile/15E148 Safari/604.1",
      "Mozilla/5.0 (iPad; CPU OS 12_5 like Mac OS X) AppleWebKit/605.1.15 Version/12.1 Mobile/15E148 Safari/604.1",
      "Mozilla/5.0 (iPod touch; CPU iPhone OS 12_5 like Mac OS X) AppleWebKit/605.1.15 Mobile/15E148 Safari/604.1",
      // An iPad asks for the desktop page.
      Mac + "Version/26.0 Safari/605.1.15",
    ).map(VolumeControl.of(_, 5) ==== VolumeControl.MuteOnly)
  )

  def others: Result = Result.all(
    List(
      (Mac + "Version/26.0 Safari/605.1.15", 0),
      ("Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 Chrome/143.0.0.0 Safari/537.36", 0),
      ("Mozilla/5.0 (Linux; Android 10; K) AppleWebKit/537.36 Chrome/143.0.0.0 Mobile Safari/537.36", 5),
      ("Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 Chrome/143.0.0.0 Safari/537.36", 10),
      ("", 0),
    ).map { case (agent, touchPoints) => VolumeControl.of(agent, touchPoints) ==== VolumeControl.BarAndMute }
  )
}
