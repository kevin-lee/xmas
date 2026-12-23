package kevinlee.xmas.message

import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.i18n.Language
import kevinlee.xmas.model.{GiftCard, PersonName, Receiver, Route}

object MessageLineSpec extends Properties {

  override def tests: List[Test] = List(
    example("the links that people already have show the English message", oldLinks),
    example("a Korean gift has the Korean message, with each greeting", korean),
  )

  private def linesOf(link: String): List[(String, LineAlign, Double, Double)] = Route.parse(link) match {
    case Route.Gift(card) => MessageLine.of(card).map(line => (line.text, line.align, line.scale, line.gap))
    case Route.Home | Route.BrokenGift => Nil
  }

  def korean: Result = Language.parse("ko").fold(Result.failure) { language =>
    val rest = List("메리 크리스마스", "새해 복 많이 받으세요!", "따뜻하고 빛나는 날들이 가득하길 바랍니다.", "따뜻한 마음을 담아,", "케빈")
    val from = PersonName.unsafeFrom("케빈")
    def textsOf(to: Option[Receiver]): List[String] = MessageLine.of(GiftCard(from, to, language)).map(_.text)
    Result.all(
      List(
        language
          .message
          .greetings
          .toList
          .map(greeting => textsOf(Some(Receiver(PersonName.unsafeFrom("지우"), greeting)))) ==== List(
          "지우에게,",
          "지우께,",
          "지우,"
        ).map(_ :: rest),
        textsOf(None) ==== rest,
      )
    )
  }

  // Do not change these links. People have them.
  def oldLinks: Result = {
    val rest = List(
      ("and a Happy New Year!", LineAlign.Middle, 1.1, 0.0),
      ("May your days be warm and bright.", LineAlign.Middle, 0.8, 0.2),
      ("With warm wishes,", LineAlign.Right, 0.8, 0.35),
      ("Kevin", LineAlign.Right, 1.0, 0.0),
    )
    Result.all(
      List(
        linesOf("#/m/WyJLZXZpbiIsIkVtbWEiXQ") ====
          ("Dear Emma,", LineAlign.Left, 1.0, 0.0) :: ("Merry Christmas", LineAlign.Middle, 1.55, 0.25) :: rest,
        linesOf("#/m/WyJLZXZpbiIsIkVtbWEiLCJuYW1lIl0") ====
          ("Emma,", LineAlign.Left, 1.0, 0.0) :: ("Merry Christmas", LineAlign.Middle, 1.55, 0.25) :: rest,
        linesOf("#/m/WyJLZXZpbiJd") ==== ("Merry Christmas", LineAlign.Middle, 1.55, 0.0) :: rest,
      )
    )
  }
}
