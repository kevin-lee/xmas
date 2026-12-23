package kevinlee.xmas.music

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object MusicPlayerControlsSpec extends Properties {

  override def tests: List[Test] = List(
    example("the play mode changes to the other mode, and back", modeToggles),
    example("a play mode text that is not a code gives no mode", modeUnknown),
    property("play and pause change only the playing state", playToggle),
    property("the mode button changes only the mode", modeButton),
    property("a new volume is from 0 to 100 and turns the sound on, and nothing else changes", volumeChange),
    property("the player starts with a track for each roll, with no history", startAnyRoll),
    property("in shuffle, the first track is the track of the roll", startShuffle),
    example("the number of a track is its place in the list, from 1", trackNumbers),
    property("2 players are equal when each part is equal", equality),
  )

  private val genMode: Gen[PlayMode] = Gen.element1(PlayMode.Shuffle, PlayMode.InOrder)

  private val genPlayer: Gen[MusicPlayer] =
    for {
      playing <- Gen.boolean
      mode    <- genMode
      volume  <- Gen.int(Range.linear(0, 100))
      muted   <- Gen.boolean
      roll    <- Gen.int(Range.linear(0, 1000))
    } yield MusicPlayer.start(playing, mode, volume, muted, roll)

  def modeToggles: Result =
    Result.all(
      List(
        PlayMode.Shuffle.toggled ==== PlayMode.InOrder,
        PlayMode.InOrder.toggled ==== PlayMode.Shuffle,
        PlayMode.Default ==== PlayMode.Shuffle,
      )
    )

  def modeUnknown: Result =
    Result.all(List(PlayMode.parse("") ==== None, PlayMode.parse("random") ==== None))

  def playToggle: Property =
    for {
      player <- genPlayer.forAll
    } yield Result.all(
      List(
        player.togglePlaying ==== player.copy(playing = !player.playing),
        player.togglePlaying.togglePlaying ==== player,
      )
    )

  def modeButton: Property =
    for {
      player <- genPlayer.forAll
    } yield Result.all(
      List(player.toggleMode ==== player.copy(mode = player.mode.toggled), player.toggleMode.toggleMode ==== player)
    )

  def volumeChange: Property =
    for {
      player  <- genPlayer.forAll
      percent <- Gen.int(Range.linear(-200, 300)).forAll
    } yield {
      val changed = player.withVolume(percent)
      Result.all(
        List(
          Result.assert(changed.volume >= 0 && changed.volume <= 100).log(changed.volume.toString),
          changed.muted ==== false,
          changed.copy(volume = player.volume, muted = player.muted) ==== player,
          Result.assert(percent < 0 || percent > 100 || changed.volume === percent),
        )
      )
    }

  def startAnyRoll: Property =
    for {
      mode   <- genMode.forAll
      volume <- Gen.int(Range.linear(-50, 200)).forAll
      roll   <- Gen.int(Range.linear(-1000, 1000)).forAll
    } yield {
      val player = MusicPlayer.start(playing = true, mode, volume, muted = false, roll)
      Result.all(
        List(
          Result.assert(Track.all.contains(player.track)),
          player.history ==== Nil,
          player.volume ==== MusicPlayer.clampVolume(volume),
          player.mode ==== mode,
        )
      )
    }

  def startShuffle: Property =
    for {
      roll <- Gen.int(Range.linear(0, Track.all.length - 1)).forAll
    } yield {
      val player = MusicPlayer.start(playing = false, PlayMode.Shuffle, 50, muted = true, roll)
      Result.all(
        List(
          Track.all.lift(roll) ==== Some(player.track),
          player.playing ==== false,
          player.muted ==== true,
        )
      )
    }

  def trackNumbers: Result =
    Track.all.map(_.number) ==== (1 to Track.all.length).toList

  def equality: Property =
    for {
      first  <- genPlayer.forAll
      second <- genPlayer.forAll
    } yield Result.all(
      List(
        (first === second) ==== (first == second),
        (first.mode === second.mode) ==== (first.mode == second.mode),
        (first.track === second.track) ==== (first.track == second.track),
      )
    )
}
