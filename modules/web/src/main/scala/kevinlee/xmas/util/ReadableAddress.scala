package kevinlee.xmas.util

import cats.syntax.all.*
import org.scalajs.dom
import tyrian.LocationDetails

import scala.scalajs.js
import scala.util.Try

/** Keeps the address of the page readable for Tyrian.
  *
  * Tyrian decodes the query of the address each time the visitor moves to another page, also with the Back button. For a
  * query that it cannot decode, for example `?x=50%`, it throws an error, and then the address changes but the page does
  * not. The site itself never makes such a query.
  */
object ReadableAddress {

  /** The address with no query when Tyrian cannot read `address`, or nothing when it can. */
  def repaired(address: String): Option[String] =
    Try(LocationDetails.fromUrl(address)).fold(_ => withoutQuery(address).some, _ => none[String])

  private def withoutQuery(address: String): String = {
    val (beforeHash, hash) = address.span(_ =!= '#')
    beforeHash.takeWhile(_ =!= '?') + hash
  }

  /** Removes a query that Tyrian cannot read from the address of the page. Call it before Tyrian starts. */
  def install(): Unit =
    repaired(dom.window.location.href).foreach { address =>
      dom.window.history.replaceState(js.undefined, "", address)
    }
}
