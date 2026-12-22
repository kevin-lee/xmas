package kevinlee.xmas.site

import hedgehog.*
import hedgehog.runner.*

object TrackedPageSpec extends Properties {

  override def tests: List[Test] = List(
    example("each page has its own address for the reports", addresses),
    example("the address has no file name of the base, so that index.html gives the same reports", fileName),
    example("each page has its own title", titles),
  )

  def addresses: Result =
    TrackedPage.all.map(_.address("https://xmas.kevinly.dev/")) ==== List(
      "https://xmas.kevinly.dev/",
      "https://xmas.kevinly.dev/share",
      "https://xmas.kevinly.dev/gift",
      "https://xmas.kevinly.dev/broken-link",
    )

  def fileName: Result =
    (TrackedPage.all.map(_.address("https://kevin-lee.github.io/xmas/index.html")) ====
      TrackedPage.all.map(_.address("https://kevin-lee.github.io/xmas/")))
      .and(TrackedPage.Gift.address("https://kevin-lee.github.io/xmas/") ==== "https://kevin-lee.github.io/xmas/gift")

  def titles: Result =
    TrackedPage.all.map(_.title) ==== List(Site.Title, "Share the link", "A gift", "A broken link")
}
