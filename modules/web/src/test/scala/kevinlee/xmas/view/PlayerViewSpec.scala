package kevinlee.xmas.view

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.app.{Capabilities, Model, Msg, Update}
import kevinlee.xmas.i18n.{Languages, SiteTexts}
import kevinlee.xmas.model.{GiftCard, PersonName, Receiver, Route}
import kevinlee.xmas.music.{MusicPlayer, PlayMode, Playlist, VolumeControl}

/** Tests of the HTML of the volume control in the music player. */
object PlayerViewSpec extends Properties {

  override def tests: List[Test] = List(
    example("the mute button and the volume bar are on the sleeve, between the times and the keys", onSleeve),
    example("on an iPhone or iPad, the mute button is one of the keys and there is no volume bar", muteOnly),
    example("the mute button and the volume bar show that there is no sound", silent),
    example("the record, the title and the album open the playlist in a new tab", playlistLinks),
  )

  private val texts: SiteTexts.Player = Languages.English.texts.player

  private val player: MusicPlayer = MusicPlayer.start(playing = true, PlayMode.InOrder, 45, muted = false, 0)

  private def html(volume: VolumeControl, msgs: Msg*): String = {
    val card         = GiftCard(PersonName.unsafeFrom("Kevin"), none[Receiver], Languages.English.language)
    val capabilities = Capabilities(webgl = true, coarsePointer = false, canShare = false, volume)
    val start        = Model.initial("https://xmas.kevinly.dev/", Languages.English, Route.Gift(card))
    val (model, _)   =
      Update.all(start, Msg.CapabilitiesDetected(capabilities) :: Msg.MusicLoaded(player) :: msgs.toList)
    PlayerView.view(model).fold("")(_.toString)
  }

  /** The labels of the buttons after the record button, in their order. */
  private def labels(html: String): List[String] =
    "<button[^>]*class=\"ct-key[^>]*>"
      .r
      .findAllIn(html)
      .toList
      .flatMap("aria-label=\"([^\"]*)\"".r.findFirstMatchIn(_).map(_.group(1)))

  private def bar(html: String): Option[String] =
    "<input[^>]*>".r.findAllIn(html).find(_.contains("aria-label=\"" + texts.volume + "\""))

  private def has(text: String, part: String): Result = Result.assert(text.contains(part)).log(text + " has no " + part)

  private val keys: List[String] =
    List(texts.previous, texts.pause, texts.next, texts.mode + ": " + texts.inOrder)

  def onSleeve: Result = {
    val page  = html(VolumeControl.BarAndMute, Msg.SetVolume(70))
    val input = bar(page).getOrElse("")
    Result.all(
      List(
        labels(page) ==== ((texts.mute :: keys) ++ List(texts.fold)),
        has(input, "value=\"70\""),
        has(input, "min=\"0\""),
        has(input, "max=\"100\""),
        has(input, "aria-valuetext=\"70%\""),
        // The style sheet puts the parts of the player in this order.
        List("ct-deck", "ct-sleeve", "ct-seek", "ct-times", "ct-sound", "ct-keys").map(page.indexOf(_)).sorted ====
          List("ct-deck", "ct-sleeve", "ct-seek", "ct-times", "ct-sound", "ct-keys").map(page.indexOf(_)),
        has(page, "ct-sound"),
      )
    )
  }

  def muteOnly: Result = {
    val page  = html(VolumeControl.MuteOnly)
    val muted = html(VolumeControl.MuteOnly, Msg.ToggleMuted)
    Result.all(
      List(
        labels(page) ==== (keys ++ List(texts.mute, texts.fold)),
        labels(muted) ==== (keys ++ List(texts.unmute, texts.fold)),
        bar(page) ==== none[String],
        Result.assert(!page.contains("ct-sound")),
      )
    )
  }

  def silent: Result = {
    val muted = html(VolumeControl.BarAndMute, Msg.ToggleMuted)
    val zero  = html(VolumeControl.BarAndMute, Msg.SetVolume(0))
    Result.all(
      List(muted, zero).flatMap(page =>
        List(
          labels(page).headOption ==== texts.unmute.some,
          has(page, "ct-sound silent"),
          has(bar(page).getOrElse(""), "aria-valuetext=\"" + texts.muted + "\""),
        )
      ) ++ List(
        // The bar keeps the place of the volume that comes back.
        has(bar(muted).getOrElse(""), "value=\"45\""),
        has(bar(zero).getOrElse(""), "value=\"0\""),
      )
    )
  }

  def playlistLinks: Result = {
    val links = "<a [^>]*>".r.findAllIn(html(VolumeControl.BarAndMute)).toList
    Result.all(
      (links.length ==== 3) :: links.flatMap(link =>
        List(
          has(link, "href=\"" + Playlist.Link + "\""),
          has(link, "target=\"_blank\""),
          has(link, "rel=\"noopener noreferrer\""),
        )
      )
    )
  }
}
