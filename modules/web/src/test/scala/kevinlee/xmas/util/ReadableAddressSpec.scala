package kevinlee.xmas.util

import hedgehog.*
import hedgehog.runner.*
import tyrian.LocationDetails

/** Tests of [[ReadableAddress.repaired]]. */
object ReadableAddressSpec extends Properties {

  override def tests: List[Test] = List(
    property("an address that Tyrian can read stays as it is", readable),
    property("an address with a query that Tyrian cannot decode loses only the query", unreadable),
    example("the part after # does not count as a query", onlyHash),
  )

  private val site: String = "https://xmas.kevinly.dev/"

  private def genWord: Gen[String] = Gen.string(Gen.alphaNum, Range.linear(1, 10))

  private def genHash: Gen[String] =
    Gen.choice1(Gen.constant(""), Gen.constant("#/"), genWord.map("#/m/" + _), genWord.map("#?m=" + _))

  /** A query with letters, a space as `+`, a `%` that is encoded, and Korean letters in UTF-8. */
  private def genQuery: Gen[String] =
    for {
      name  <- genWord
      value <- genWord
      end   <- Gen.element1("", "+a", "%25", "%ED%95%9C", "&b", "&b=")
    } yield "?" + name + "=" + value + end

  /** The end of a query that is not valid: a `%` with no 2 hex digits after it, or bytes that are not UTF-8. */
  private def genBrokenEnd: Gen[String] = Gen.element1("%", "%4", "%zz", "%E9", "%&b=1")

  def readable: Property =
    for {
      query <- Gen.choice1(Gen.constant(""), genQuery).log("query")
      hash  <- genHash.log("hash")
    } yield ReadableAddress.repaired(site + query + hash) ==== None

  def unreadable: Property =
    for {
      query  <- genQuery.log("query")
      broken <- genBrokenEnd.log("broken")
      hash   <- genHash.log("hash")
    } yield {
      val repaired = ReadableAddress.repaired(site + query + broken + hash)
      Result.all(
        List(
          repaired ==== Some(site + hash),
          // Tyrian can read the new address. It throws when it cannot.
          repaired.map(LocationDetails.fromUrl(_).url) ==== Some(site + hash),
        )
      )
    }

  def onlyHash: Result =
    Result.all(
      List("#?m=50%", "#/m/50%", "#50%").map(hash => ReadableAddress.repaired(site + hash) ==== None)
    )
}
