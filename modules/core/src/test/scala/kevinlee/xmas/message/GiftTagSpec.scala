package kevinlee.xmas.message

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.XmasGens
import kevinlee.xmas.model.PersonName

object GiftTagSpec extends Properties {

  override def tests: List[Test] = List(
    property("the tag has the name of the receiver", named),
    example("the tag of a gift with no name says that it is for the visitor", forAnyone),
  )

  def named: Property =
    for {
      name <- XmasGens.genName.forAll
    } yield GiftTag.of(name.some) ==== GiftTag("To".some, name.value)

  def forAnyone: Result = GiftTag.of(none[PersonName]) ==== GiftTag(none[String], "For you")
}
