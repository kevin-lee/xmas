package kevinlee.xmas.view

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.app.{Model, Msg, RoomState, Update}
import kevinlee.xmas.model.{Greeting, Route}
import kevinlee.xmas.util.EnterKey

/** Tests of the HTML of the form. */
object PageViewSpec extends Properties {

  override def tests: List[Test] = List(
    example("the form has the inputs From and To, and the greetings only with a name in To", inputs),
    example("the next input of From is To", afterFrom),
    example("the next input of To is the chosen greeting, and only that greeting is checked", afterTo),
    example("Enter in a greeting has no next input", afterGreeting),
    example("the keyboard of a phone shows Next in From and Done in To", keyLabels),
  )

  private val home: Model =
    Model.initial("https://xmas.kevinly.dev/", Route.Home).copy(room = RoomState.Missing)

  /** The attributes of each input of the form after `msgs`, as text. */
  private def inputsAfter(msgs: Msg*): List[String] = {
    val (model, _) = Update.all(home, msgs.toList)
    "<input[^>]*>".r.findAllIn(PageView.view(model).toString).toList
  }

  private def attributeOf(name: String)(input: String): Option[String] =
    (" " + name + "=\"([^\"]*)\"").r.findFirstMatchIn(input).map(_.group(1))

  private def attributes(name: String, msgs: Msg*): List[Option[String]] =
    inputsAfter(msgs*).map(attributeOf(name))

  def inputs: Result = Result.all(
    List(
      attributes("type") ==== List("text".some, "text".some),
      attributes("id").take(2) ==== List(Ids.From.some, Ids.To.some),
      attributes("type", Msg.ToTyped("Emma")) ==== List("text".some, "text".some, "radio".some, "radio".some),
    )
  )

  def afterFrom: Result = Result.all(
    List(List.empty[Msg], List(Msg.FromTyped("Kevin"))).map(msgs =>
      attributes(EnterKey.NextId, msgs*).headOption ==== Ids.To.some.some
    )
  )

  def afterTo: Result = Result.all(
    Greeting.all.map { greeting =>
      val msgs = List(Msg.ToTyped("Emma"), Msg.GreetingChosen(greeting))
      Result.all(
        List(
          attributes(EnterKey.NextId, msgs*).lift(1).flatten ==== Ids.greeting(greeting).some,
          // The style sheet highlights the greeting with the attribute `checked`.
          inputsAfter(msgs*).filter(_.contains(" checked")).flatMap(attributeOf("id")) ====
            List(Ids.greeting(greeting)),
        )
      )
    }
  )

  def afterGreeting: Result =
    attributes(EnterKey.NextId, Msg.FromTyped("Kevin"), Msg.ToTyped("Emma")).drop(2) ==== List(none, none)

  def keyLabels: Result =
    attributes("enterkeyhint", Msg.FromTyped("Kevin"), Msg.ToTyped("Emma")).take(2) ====
      List("next".some, "done".some)
}
