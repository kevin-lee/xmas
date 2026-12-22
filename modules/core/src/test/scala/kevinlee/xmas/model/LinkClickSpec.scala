package kevinlee.xmas.model

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object LinkClickSpec extends Properties {

  override def tests: List[Test] = List(
    property("a plain click on a new-tab link to a web page gives the address", plainClick),
    property("a click with a modifier key gives no address", withModifier),
    property("a click with another button gives no address", otherButton),
    property("a click that other code already stopped gives no address", alreadyPrevented),
    property("a link with no target or another target gives no address", otherTarget),
    property("a link with no address or an address that is not http or https gives no address", otherHref),
  )

  private val genUrl: Gen[String] =
    for {
      scheme <- Gen.element1("https://", "http://")
      host   <- Gen.string(Gen.alphaNum, Range.linear(1, 20))
    } yield scheme + host + ".dev/"

  private def click(url: String): LinkClick =
    LinkClick(button = 0, modifier = false, prevented = false, target = "_blank".some, href = url.some)

  def plainClick: Property =
    for {
      url <- genUrl.log("url")
    } yield LinkClick.newTabUrl(click(url)) ==== url.some

  def withModifier: Property =
    for {
      url <- genUrl.log("url")
    } yield LinkClick.newTabUrl(click(url).copy(modifier = true)) ==== none[String]

  def otherButton: Property =
    for {
      url    <- genUrl.log("url")
      button <- Gen.int(Range.linear(1, 4)).log("button")
    } yield LinkClick.newTabUrl(click(url).copy(button = button)) ==== none[String]

  def alreadyPrevented: Property =
    for {
      url <- genUrl.log("url")
    } yield LinkClick.newTabUrl(click(url).copy(prevented = true)) ==== none[String]

  def otherTarget: Property =
    for {
      url    <- genUrl.log("url")
      target <- Gen.element1(none[String], "_self".some, "_top".some, "".some, "_BLANKX".some).log("target")
    } yield LinkClick.newTabUrl(click(url).copy(target = target)) ==== none[String]

  def otherHref: Property =
    for {
      href <- Gen
                .element1(none[String], "#/en/retro".some, "mailto:a@b.dev".some, "javascript:void(0)".some, "".some)
                .log("href")
    } yield LinkClick.newTabUrl(click("https://a.dev/").copy(href = href)) ==== none[String]
}
