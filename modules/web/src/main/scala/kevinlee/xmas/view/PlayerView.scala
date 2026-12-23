package kevinlee.xmas.view

import cats.syntax.all.*
import kevinlee.xmas.app.{Model, Msg}
import kevinlee.xmas.music.{MusicPlayer, PlayMode, Playlist, VolumeControl}
import kevinlee.xmas.room.RecordPlayerPanel
import tyrian.Html
import tyrian.Html.*

/** The music player in the top right corner of the gift page. It looks like the turntable on the
  * record console of the room: a walnut deck with a platter, a record and a tonearm, a record
  * sleeve, and a row of keys at the bottom.
  *
  *  - The record turns and the tonearm moves in while the music plays.
  *  - The sleeve has the title of the track, the name of the playlist, the number of the track and
  *    the place in the track. The visitor can move the place.
  *  - The record, the title and the name of the playlist open the page of the playlist in a new tab.
  *  - The keys are Previous, Play or Pause, Next, the play mode and the key that hides the player.
  *  - The sleeve also has the mute button and the volume bar. On an iPhone or iPad there is no volume
  *    bar, and the mute button is one of the keys (see [[VolumeControl]]).
  *
  * The visitor can collapse the player to a small record button, and open it again with that button
  * or with a click on the turntable in the room (see [[RecordPlayerPanel]]).
  */
object PlayerView {

  def view(model: Model): Option[Html[Msg]] =
    model
      .music
      .map(player => turntable(model.shownPlayer, player, model.volumeControl, model.musicTime, model.musicDuration))

  def turntable(
    panel: RecordPlayerPanel,
    player: MusicPlayer,
    volumeControl: VolumeControl,
    seconds: Double,
    duration: Double,
  ): Html[Msg] = {
    val classes = List(
      "ct".some,
      panel.code.some,
      Option.when(player.playing)("playing"),
    ).flatten
    div(cls := classes.mkString(" "), attribute("role", "region"), attribute("aria-label", Texts.MusicPlayer))(
      // The button of the collapsed player: a small record.
      button(
        id := Ids.PlayerTab,
        cls := "ct-tab",
        attribute("aria-expanded", "false"),
        attribute("aria-controls", Ids.PlayerBody),
        attribute("aria-label", Texts.MusicUnfold),
        attribute("title", Texts.MusicUnfold),
        onClick(Msg.OpenPlayer),
      )(),
      div(id := Ids.PlayerBody, cls := "ct-body")(
        div(cls := "ct-deck", attribute("aria-hidden", "true"))(
          span(cls := "ct-platter")(record),
          span(cls := "ct-arm")(
            span(cls := "ct-arm-pivot")(),
            span(cls := "ct-arm-tube")(),
            span(cls := "ct-arm-head")(),
          ),
          span(cls := "ct-lamp")(),
        ),
        sleeve(player, volumeControl, seconds, duration),
        keys(player, volumeControl),
      ),
    )
  }

  private val openPlaylist: String = Texts.openPlaylist(Playlist.Title)

  /** The attributes of a link that opens the page of the playlist in a new tab.
    *
    * Tyrian stops the click on a link with no click handler of its own and opens the page later, and
    * Safari on iOS blocks a new tab that does not open from the tap itself. So the link has a
    * handler that does not stop the click, and `NewTabLinks` opens the page during the click.
    */
  private val playlistLink: List[tyrian.Attr[Msg]] = List(
    href := Playlist.Link,
    target := "_blank",
    attribute("rel", "noopener noreferrer"),
    title := openPlaylist,
    onClick(Msg.NoOp).noPreventDefault,
  )

  /** The record on the platter. The deck is hidden from a screen reader, so the link is not in the
    * order of the Tab key: the title and the name of the playlist are links to the same page.
    */
  private val record: Html[Msg] = a(List(cls := "ct-record link", attribute("tabindex", "-1")) ++ playlistLink)()

  private def sleeve(
    player: MusicPlayer,
    volumeControl: VolumeControl,
    seconds: Double,
    duration: Double,
  ): Html[Msg] = {
    val length  = math.max(1, math.ceil(duration).toInt)
    val percent = math.min(100.0, math.max(0.0, seconds / length.toDouble * 100.0))
    val sound   = volumeControl match {
      case VolumeControl.BarAndMute => List(soundRow(player))
      case VolumeControl.MuteOnly => Nil
    }
    div(cls := "ct-sleeve")(
      List(
        // The label has the title of the track too, because it replaces the text in the link.
        a(
          List(
            cls := "ct-title link",
            attribute("aria-label", player.track.title + ". " + openPlaylist)
          ) ++ playlistLink
        )(text(player.track.title)),
        span(cls := "ct-album")(
          a(List(cls := "ct-album-name link", attribute("aria-label", openPlaylist)) ++ playlistLink)(
            text(Playlist.Title)
          ),
          span(cls := "ct-count")(text(player.track.number.toString + " / " + MusicPlayer.TrackCount.toString)),
        ),
        input(
          cls := "ct-bar ct-seek",
          attribute("type", "range"),
          attribute("min", "0"),
          attribute("max", length.toString),
          attribute("step", "1"),
          value := math.floor(seconds).toInt.toString,
          styles("--progress" -> (percent.toString + "%")),
          attribute("aria-label", Texts.MusicSeek),
          attribute("aria-valuetext", MusicPlayer.formatTime(seconds)),
          onInput(text => text.toDoubleOption.fold(Msg.NoOp)(Msg.SeekMusic.apply)),
        ),
        span(cls := "ct-times")(
          span(text(MusicPlayer.formatTime(seconds))),
          span(text(MusicPlayer.formatTime(duration))),
        ),
      ) ++ sound
    )
  }

  /** The line with the mute button, the volume bar and the volume in percent. While there is no sound,
    * the bar keeps the place of the volume that comes back.
    */
  private def soundRow(player: MusicPlayer): Html[Msg] = {
    val percent = player.volume.toString + "%"
    val shown   = if (player.isSilent) Texts.MusicMuted else percent
    div(cls := (if (player.isSilent) "ct-sound silent" else "ct-sound"))(
      muteKey(player),
      input(
        cls := "ct-bar",
        attribute("type", "range"),
        attribute("min", "0"),
        attribute("max", "100"),
        attribute("step", "1"),
        value := player.volume.toString,
        styles("--progress" -> percent),
        attribute("aria-label", Texts.MusicVolume),
        attribute("aria-valuetext", shown),
        onInput(text => MusicPlayer.parseVolume(text).fold(Msg.NoOp)(Msg.SetVolume.apply)),
      ),
      span(cls := "ct-percent", attribute("aria-hidden", "true"))(text(shown)),
    )
  }

  private def muteKey(player: MusicPlayer): Html[Msg] =
    if (player.isSilent) key("muted", Texts.MusicUnmute, Msg.ToggleMuted)
    else key("volume", Texts.MusicMute, Msg.ToggleMuted)

  private def keys(player: MusicPlayer, volumeControl: VolumeControl): Html[Msg] = {
    val (modeIcon, modeName) = player.mode match {
      case PlayMode.Shuffle => ("shuffle", Texts.MusicShuffle)
      case PlayMode.InOrder => ("in-order", Texts.MusicInOrder)
    }
    val mute                 = volumeControl match {
      case VolumeControl.BarAndMute => Nil
      case VolumeControl.MuteOnly => List(muteKey(player))
    }
    val fold                 = button(
      id := Ids.PlayerFold,
      cls := "ct-key ct-fold",
      attribute("aria-expanded", "true"),
      attribute("aria-controls", Ids.PlayerBody),
      attribute("aria-label", Texts.MusicFold),
      attribute("title", Texts.MusicFold),
      onClick(Msg.CollapsePlayer),
    )(icon("stow"))
    div(cls := "ct-keys")(
      List(
        key("prev", Texts.MusicPrevious, Msg.MusicPrevious),
        if (player.playing) key("pause", Texts.MusicPause, Msg.ToggleMusic)
        else key("play", Texts.MusicPlay, Msg.ToggleMusic),
        key("next", Texts.MusicNext, Msg.MusicNext),
        key(modeIcon, Texts.MusicMode + ": " + modeName, Msg.ToggleMusicMode),
      ) ++ mute :+ fold
    )
  }

  private def icon(name: String): Html[Msg] =
    span(cls := "k-icon k-icon-" + name, attribute("aria-hidden", "true"))()

  private def key(name: String, label: String, msg: Msg): Html[Msg] =
    button(cls := "ct-key", attribute("aria-label", label), attribute("title", label), onClick(msg))(icon(name))
}
