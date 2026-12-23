package kevinlee.xmas.music

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object MusicPlayerSpec extends Properties {

  override def tests: List[Test] = List(
    example("there are 8 tracks with different files, in the order of the album", allTracks),
    example("the file names come from the titles, in the folder of the playlist", fileNames),
    example("the name of an audio file needs no escape in an address", plainFileNames),
    property("in order, the next track is the next in the list, and the last goes to the first", nextInOrder),
    property("in shuffle, the next track is never the current track", nextShuffle),
    property("in shuffle, each other track can come next", shuffleReachesAll),
    property("Previous after Next goes back to the same track", previousAfterNext),
    property("Previous with no history goes to the track before in the list", previousWithoutHistory),
    property("the history never has more than the maximum", historyLimit),
    property("in order, the first track is the first in the list", startInOrder),
    property("the play mode can be read from its code", modeRoundTrip),
    property("mute toggles, and changes nothing else when the volume is not 0", muteToggle),
    property("with the volume at 0, the button turns the sound on at the default volume", soundFromZero),
    property("the player is silent when it is muted or its volume is 0", silence),
    property("a volume is always from 0 to 100", clampedVolume),
    property("a volume can be read from its text", parseVolumeText),
    example("a text that is not a number gives no volume", parseInvalid),
    example("a time shows as m:ss", formatTime),
  )

  def allTracks: Result = Result.all(
    List(
      Track.all.map(_.title) ==== List(
        "Golden Windows",
        "Snowy Evening Town",
        "Pine & Candlelight",
        "Cobblestone Carol",
        "Hearthside Glow",
        "Tinsel & Starlight",
        "Midnight Sleighbell",
        "Fireside Carol",
      ),
      Track.all.map(_.path).distinct.length ==== 8,
    )
  )

  def fileNames: Result = Result.all(
    List(
      Track.GoldenWindows.path ==== "assets/audio/its-christmas-again/golden-windows.mp3",
      Track.PineAndCandlelight.path ==== "assets/audio/its-christmas-again/pine-and-candlelight.mp3",
    )
  )

  private val genTrack: Gen[Track] = Gen.element1(Track.all.head, Track.all.tail*)

  private val genMode: Gen[PlayMode] = Gen.element1(PlayMode.Shuffle, PlayMode.InOrder)

  private val genRoll: Gen[Int] = Gen.int(Range.linear(Int.MinValue, Int.MaxValue))

  private val genPlayer: Gen[MusicPlayer] =
    for {
      playing <- Gen.boolean
      mode    <- genMode
      volume  <- Gen.int(Range.linear(0, 100))
      muted   <- Gen.boolean
      track   <- genTrack
      history <- genTrack.list(Range.linear(0, 10))
    } yield MusicPlayer(playing, mode, volume, muted, track, history)

  def plainFileNames: Result =
    Result.all(
      Track.all.map { track =>
        Result
          .assert(track.path.forall(char => char.isDigit || (char >= 'a' && char <= 'z') || "/-.".contains(char)))
          .log(track.path)
      }
    )

  def nextInOrder: Property =
    for {
      track <- genTrack.forAll
      roll  <- genRoll.forAll
    } yield {
      val tracks   = Track.all
      val expected =
        if (tracks.lastOption.contains(track)) tracks.headOption else tracks.lift(tracks.indexOf(track) + 1)
      MusicPlayer.nextTrack(PlayMode.InOrder, track, roll).some ==== expected
    }

  def nextShuffle: Property =
    for {
      track <- genTrack.forAll
      roll  <- genRoll.forAll
    } yield Result.diff(MusicPlayer.nextTrack(PlayMode.Shuffle, track, roll), track)(_ =!= _)

  def shuffleReachesAll: Property =
    for {
      track <- genTrack.forAll
    } yield {
      val tracks  = Track.all
      val reached = (0 until tracks.length).map(MusicPlayer.nextTrack(PlayMode.Shuffle, track, _)).toSet
      reached ==== tracks.filterNot(_ === track).toSet
    }

  def previousAfterNext: Property =
    for {
      player <- genPlayer.forAll
      roll   <- genRoll.forAll
    } yield {
      val back = player.next(roll).previous
      Result.all(List(back.track ==== player.track, back.history ==== player.history.take(MusicPlayer.MaxHistory - 1)))
    }

  def previousWithoutHistory: Property =
    for {
      player <- genPlayer.forAll
    } yield {
      val tracks   = Track.all
      val expected =
        if (tracks.headOption.contains(player.track)) tracks.lastOption
        else tracks.lift(tracks.indexOf(player.track) - 1)
      player.copy(history = Nil).previous.track.some ==== expected
    }

  def historyLimit: Property =
    for {
      player <- genPlayer.forAll
      rolls  <- genRoll.list(Range.linear(0, 120)).forAll
    } yield {
      val after = rolls.foldLeft(player)(_.next(_))
      Result.diff(after.history.length, MusicPlayer.MaxHistory)(_ <= _)
    }

  def startInOrder: Property =
    for {
      roll <- genRoll.forAll
    } yield MusicPlayer.start(playing = true, PlayMode.InOrder, 45, muted = false, roll).track.some ====
      Track.all.headOption

  def modeRoundTrip: Property =
    for {
      mode <- genMode.forAll
    } yield PlayMode.parse(mode.code) ==== Some(mode)

  def muteToggle: Property =
    for {
      volume <- Gen.int(Range.linear(1, 100)).forAll
      player <- genPlayer.map(_.copy(volume = volume)).forAll
    } yield {
      val toggled = player.toggleMuted
      Result.all(
        List(
          toggled.muted ==== !player.muted,
          toggled.copy(muted = player.muted) ==== player,
          toggled.toggleMuted ==== player
        )
      )
    }

  def soundFromZero: Property =
    for {
      player <- genPlayer.map(_.copy(volume = 0)).forAll
    } yield player.toggleMuted ==== player.copy(volume = MusicPlayer.DefaultVolume, muted = false)

  def silence: Property =
    for {
      player <- genPlayer.forAll
    } yield Result.all(
      List(
        player.isSilent ==== (player.muted || player.volume === 0),
        player.toggleMuted.isSilent ==== !player.isSilent,
      )
    )

  def clampedVolume: Property =
    for {
      percent <- Gen.int(Range.linear(-1000, 1000)).forAll
    } yield {
      val clamped = MusicPlayer.clampVolume(percent)
      Result.all(
        List(
          Result.diff(clamped, 0)(_ >= _),
          Result.diff(clamped, 100)(_ <= _),
          if (percent >= 0 && percent <= 100) clamped ==== percent else Result.success,
        )
      )
    }

  def parseVolumeText: Property =
    for {
      percent <- Gen.int(Range.linear(-1000, 1000)).forAll
    } yield MusicPlayer.parseVolume(" " + percent.toString + " ") ==== Some(MusicPlayer.clampVolume(percent))

  def parseInvalid: Result =
    Result.all(List(MusicPlayer.parseVolume("") ==== None, MusicPlayer.parseVolume("loud") ==== None))

  def formatTime: Result =
    Result.all(
      List(
        MusicPlayer.formatTime(0.0) ==== "0:00",
        MusicPlayer.formatTime(65.9) ==== "1:05",
        MusicPlayer.formatTime(181.5) ==== "3:01",
        MusicPlayer.formatTime(Double.NaN) ==== "0:00",
      )
    )
}
