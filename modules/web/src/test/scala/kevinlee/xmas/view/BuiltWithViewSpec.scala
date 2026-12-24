package kevinlee.xmas.view

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.app.{Model, Msg, RoomState, Update}
import kevinlee.xmas.i18n.{Languages, SiteLanguage, SiteTexts}
import kevinlee.xmas.model.{GiftCard, PersonName, Receiver, Route}
import kevinlee.xmas.site.{BuiltWith, Site, StackGroup, StackLogo}

/** Tests of the HTML of the Built with Scala button and of its pop-up. */
object BuiltWithViewSpec extends Properties {

  override def tests: List[Test] = List(
    example("the form and the link show the badge with the logo and the words", badge),
    example("the gift shows only the logo, and its button has a label", logoOnly),
    example("the loading screen and the welcome screen have no button", noButton),
    example("the pop-up shows only while it is open", popUpOnlyOpen),
    example("the pop-up lists each item with its text and a link that opens in a new tab", lists),
    example("each item has its logo before its name, in the same link", itemLogos),
    example("the pop-up has a link to the source code, with the GitHub logo and its words", sourceLink),
    example("the badge and the pop-up are in the language of the site", korean),
    example("a click outside the pop-up closes it, and a click in it does not", clicks),
  )

  private val texts: SiteTexts = Languages.English.texts

  private val card: GiftCard = GiftCard(PersonName.unsafeFrom("Kevin"), none[Receiver], Languages.English.language)

  private def ready(route: Route): Model =
    Model.initial("https://xmas.kevinly.dev/", Languages.English, route).copy(room = RoomState.Ready)

  private val form: Model = ready(Route.Home)
  private val gift: Model = ready(Route.Gift(card))

  private def after(model: Model, msgs: Msg*): Model = {
    val (last, _) = Update.all(model, msgs.toList)
    last
  }

  private def html(model: Model): String = PageView.view(model).toString

  private def count(text: String, part: String): Int = text.sliding(part.length).count(_ === part)

  private val button: String = "id=\"" + Ids.BuiltWithButton + "\""

  private def has(text: String, part: String): Result = Result.assert(text.contains(part)).log(text + " has no " + part)

  private def hasNot(text: String, part: String): Result =
    Result.assert(!text.contains(part)).log(text + " has " + part)

  /** What both kinds of the button have. */
  private def common(page: String): List[Result] = List(
    count(page, button) ==== 1,
    has(page, "aria-label=\"" + texts.builtWith.hint + "\""),
    has(page, "aria-haspopup=\"dialog\""),
    has(page, "src=\"assets/scala-logo.svg\""),
  )

  def badge: Result = {
    val link = after(form, Msg.FromTyped("Kevin"), Msg.WithoutNameSet(true), Msg.WrapGift)
    Result.all(List(form, link).map(html).flatMap { page =>
      has(page, ">Built with Scala<") :: has(page, ">Scala 3 · Scala.js · Tyrian<") :: common(page)
    })
  }

  def logoOnly: Result = {
    val page = html(gift)
    Result.all(hasNot(page, ">Built with Scala<") :: hasNot(page, "Tyrian") :: common(page))
  }

  def noButton: Result = Result.all(
    List(
      form.copy(room = RoomState.Loading),
      gift.copy(room = RoomState.Loading),
      after(gift, Msg.MusicBlocked),
    ).map(model => count(html(model), button) ==== 0)
  )

  def popUpOnlyOpen: Result = Result.all(
    List(form, gift).flatMap { model =>
      val open = after(model, Msg.OpenBuiltWith)
      List(
        count(html(model), "<dialog") ==== 0,
        count(html(open), "<dialog id=\"" + Ids.BuiltWithDialog + "\"") ==== 1,
        count(html(after(open, Msg.BuiltWithClosed)), "<dialog") ==== 0,
      )
    }
  )

  def lists: Result = {
    val page  = BuiltWithView.popUp(after(form, Msg.OpenBuiltWith)).fold("")(_.toString)
    val links = "<a [^>]*>".r.findAllIn(page).toList
    Result.all(
      List(
        has(page, "aria-labelledby=\"" + Ids.BuiltWithTitle + "\""),
        has(page, "aria-label=\"" + texts.builtWith.close + "\""),
        // One more link goes to the source code.
        links.length ==== BuiltWith.all.length + 1,
        links.filterNot(_.contains("target=\"_blank\"")) ==== Nil,
        links.filterNot(_.contains("rel=\"noopener noreferrer\"")) ==== Nil,
      ) ++
        StackGroup.all.map(group => has(page, ">" + group.label(texts.builtWith) + "<")) ++
        BuiltWith.all.flatMap { item =>
          List(
            has(page, "href=\"" + item.link + "\""),
            has(page, ">" + item.name + "<"),
            has(page, ">" + item.host + "<"),
            has(page, ">" + item.about(texts.libraries) + "<"),
          )
        }
    )
  }

  /** The links of the pop-up as the address, the logo and the rest of the HTML in the link. */
  private def linksWithLogo(page: String): List[(String, String, String)] =
    """<a [^>]*href="([^"]*)"[^>]*><img [^>]*src="([^"]*)"[^>]*>(.*?)</a>"""
      .r
      .findAllMatchIn(page)
      .map(link => (link.group(1), link.group(2), link.group(3)))
      .toList

  def itemLogos: Result = {
    val links = linksWithLogo(BuiltWithView.popUp(after(form, Msg.OpenBuiltWith)).fold("")(_.toString))
    Result.all(BuiltWith.all.map { item =>
      links
        .collect {
          case (link, logo, words) if link === item.link => (logo, words.contains(">" + item.name + "<"))
        } ====
        List((item.logo.path, true))
    })
  }

  def sourceLink: Result = Result.all(Languages.sites.map { site =>
    val start = after(form, Msg.SiteLanguageChosen(site))
    val links = linksWithLogo(BuiltWithView.popUp(after(start, Msg.OpenBuiltWith)).fold("")(_.toString))
    links.collect {
      case (link, logo, words) if link === Site.Repository =>
        (logo, words.contains(">" + site.texts.builtWith.source + "<"))
    } ==== List((StackLogo.GitHub.path, true))
  })

  def korean: Result = SiteLanguage.parse("ko").fold(Result.failure) { site =>
    val start = after(form, Msg.SiteLanguageChosen(site))
    val page  = BuiltWithView.popUp(after(start, Msg.OpenBuiltWith)).fold("")(_.toString)
    val words = StackGroup.all.map(_.label(site.texts.builtWith)) ++ BuiltWith.all.map(_.about(site.texts.libraries))
    val old   = StackGroup.all.map(_.label(texts.builtWith)) ++ BuiltWith.all.map(_.about(texts.libraries))
    Result.all(
      List(has(html(start), ">Scala로 만들었어요<"), has(page, ">Scala로 만들었어요<"), has(page, "aria-label=\"닫기\"")) ++
        words.map(word => has(page, ">" + word + "<")) ++ old.map(word => hasNot(page, ">" + word + "<"))
    )
  }

  def clicks: Result = Result.all(
    List(
      Result.assert(PopUpView.clickIn(onDialog = true, Msg.CloseBuiltWith) == Msg.CloseBuiltWith),
      Result.assert(PopUpView.clickIn(onDialog = false, Msg.CloseBuiltWith) == Msg.NoOp),
    )
  )
}
