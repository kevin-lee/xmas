package kevinlee.xmas.view

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.app.{Model, Msg, RoomState, Update}
import kevinlee.xmas.model.{GiftCard, PersonName, Receiver, Route}
import kevinlee.xmas.site.{BuiltWith, StackGroup}

/** Tests of the HTML of the Built with Scala button and of its pop-up. */
object BuiltWithViewSpec extends Properties {

  override def tests: List[Test] = List(
    example("the form and the link show the badge with the logo and the words", badge),
    example("the gift shows only the logo, and its button has a label", logoOnly),
    example("the loading screen and the welcome screen have no button", noButton),
    example("the pop-up shows only while it is open", popUpOnlyOpen),
    example("the pop-up lists each item with its text and a link that opens in a new tab", lists),
    example("a click outside the pop-up closes it, and a click in it does not", clicks),
  )

  private val card: GiftCard = GiftCard(PersonName.unsafeFrom("Kevin"), none[Receiver])

  private def ready(route: Route): Model =
    Model.initial("https://xmas.kevinly.dev/", route).copy(room = RoomState.Ready)

  private val form: Model = ready(Route.Home)
  private val gift: Model = ready(Route.Gift(card))

  private def after(model: Model, msgs: Msg*): Model = Update.all(model, msgs.toList)._1

  private def html(model: Model): String = PageView.view(model).toString

  private def count(text: String, part: String): Int = text.sliding(part.length).count(_ === part)

  private val button: String = "id=\"" + Ids.BuiltWithButton + "\""

  private def has(text: String, part: String): Result = Result.assert(text.contains(part)).log(text + " has no " + part)

  private def hasNot(text: String, part: String): Result =
    Result.assert(!text.contains(part)).log(text + " has " + part)

  /** What both kinds of the button have. */
  private def common(page: String): List[Result] = List(
    count(page, button) ==== 1,
    has(page, "aria-label=\"" + Texts.BuiltWithHint + "\""),
    has(page, "aria-haspopup=\"dialog\""),
    has(page, "src=\"assets/scala-logo.svg\""),
  )

  def badge: Result = {
    val link = after(form, Msg.FromTyped("Kevin"), Msg.WrapGift)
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
        has(page, "aria-label=\"" + Texts.Close + "\""),
        links.length ==== BuiltWith.all.length,
        links.filterNot(_.contains("target=\"_blank\"")) ==== Nil,
        links.filterNot(_.contains("rel=\"noopener noreferrer\"")) ==== Nil,
      ) ++
        StackGroup.all.map(group => has(page, ">" + group.label + "<")) ++
        BuiltWith.all.flatMap { item =>
          List(
            has(page, "href=\"" + item.link + "\""),
            has(page, ">" + item.name + "<"),
            has(page, ">" + item.host + "<"),
            has(page, ">" + item.about + "<"),
          )
        }
    )
  }

  def clicks: Result = Result.all(
    List(
      Result.assert(BuiltWithView.clickIn(onDialog = true) == Msg.CloseBuiltWith),
      Result.assert(BuiltWithView.clickIn(onDialog = false) == Msg.NoOp),
    )
  )
}
