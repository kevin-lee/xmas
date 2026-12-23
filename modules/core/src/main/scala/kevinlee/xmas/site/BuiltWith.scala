package kevinlee.xmas.site

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}
import kevinlee.xmas.i18n.SiteTexts

/** A group in the list of what builds this site. The order is the order in the pop-up. `label` takes the
  * name of the group from the texts of the site.
  */
enum StackGroup(val code: String, val label: SiteTexts.BuiltWith => String) derives Eq, Show {
  case Language extends StackGroup("language", _.languages)
  case ScalaLibrary extends StackGroup("scala-library", _.scalaLibraries)
  case Test extends StackGroup("test", _.tests)
  case BuildTool extends StackGroup("build-tool", _.buildTools)
  case WebLibrary extends StackGroup("web-library", _.webLibraries)
}

object StackGroup {
  val all: List[StackGroup] = StackGroup.values.toList
}

/** One language, library, tool or font that builds this site. `link` is its website, or its GitHub
  * repository when it has no website. `about` takes what the site uses it for from the texts of
  * the site.
  */
final case class StackItem(name: String, group: StackGroup, link: String, about: SiteTexts.Libraries => String)

object StackItem {
  extension (item: StackItem) {

    /** The host and the path of the link, with no scheme and no `www.`, so that the visitor sees where it goes. */
    def host: String = item.link.stripPrefix("https://").stripPrefix("www.").stripSuffix("/")
  }
}

/** Scala 3 and the libraries and tools that build this site. The order is the order in the pop-up.
  * When `project/ProjectInfo.scala`, `project/plugins.sbt` or `package.json` gets a new library, add it here too, with its text in
  * each language file that has the texts of the site.
  */
object BuiltWith {

  /** The names on the badge. They are the same in each language. */
  val Stack: String = "Scala 3 · Scala.js · Tyrian"

  val all: List[StackItem] = List(
    StackItem(
      "Scala 3",
      StackGroup.Language,
      "https://www.scala-lang.org",
      _.scala3,
    ),
    StackItem(
      "Scala.js",
      StackGroup.Language,
      "https://www.scala-js.org",
      _.scalaJs,
    ),
    StackItem(
      "Tyrian",
      StackGroup.ScalaLibrary,
      "https://tyrian.indigoengine.io",
      _.tyrian,
    ),
    StackItem(
      "Cats",
      StackGroup.ScalaLibrary,
      "https://typelevel.org/cats/",
      _.cats,
    ),
    StackItem(
      "Cats Effect",
      StackGroup.ScalaLibrary,
      "https://typelevel.org/cats-effect/",
      _.catsEffect,
    ),
    StackItem(
      "Kittens",
      StackGroup.ScalaLibrary,
      "https://github.com/typelevel/kittens",
      _.kittens,
    ),
    StackItem(
      "Circe",
      StackGroup.ScalaLibrary,
      "https://circe.github.io/circe/",
      _.circe,
    ),
    StackItem(
      "refined4s",
      StackGroup.ScalaLibrary,
      "https://refined4s.kevinly.dev",
      _.refined4s,
    ),
    StackItem(
      "scala-js-dom",
      StackGroup.ScalaLibrary,
      "https://scala-js.github.io/scala-js-dom/",
      _.scalaJsDom,
    ),
    StackItem(
      "Hedgehog",
      StackGroup.Test,
      "https://hedgehogqa.github.io/scala-hedgehog/",
      _.hedgehog,
    ),
    StackItem(
      "sbt",
      StackGroup.BuildTool,
      "https://www.scala-sbt.org",
      _.sbt,
    ),
    StackItem(
      "ScalablyTyped",
      StackGroup.BuildTool,
      "https://scalablytyped.org",
      _.scalablyTyped,
    ),
    StackItem(
      "sbt-crossproject",
      StackGroup.BuildTool,
      "https://github.com/portable-scala/sbt-crossproject",
      _.sbtCrossproject,
    ),
    StackItem(
      "sbt-devoops",
      StackGroup.BuildTool,
      "https://sbt-devoops.kevinly.dev",
      _.sbtDevoops,
    ),
    StackItem(
      "sbt-github-pages",
      StackGroup.BuildTool,
      "https://sbt-github-pages.kevinly.dev",
      _.sbtGithubPages,
    ),
    StackItem(
      "Scalafmt",
      StackGroup.BuildTool,
      "https://scalameta.org/scalafmt/",
      _.scalafmt,
    ),
    StackItem(
      "Scalafix",
      StackGroup.BuildTool,
      "https://scalacenter.github.io/scalafix/",
      _.scalafix,
    ),
    StackItem(
      "Vite",
      StackGroup.BuildTool,
      "https://vite.dev",
      _.vite,
    ),
    StackItem(
      "vite-plugin-scalajs",
      StackGroup.BuildTool,
      "https://github.com/scala-js/vite-plugin-scalajs",
      _.vitePluginScalajs,
    ),
    StackItem(
      "TypeScript",
      StackGroup.BuildTool,
      "https://www.typescriptlang.org",
      _.typescript,
    ),
    StackItem(
      "three.js",
      StackGroup.WebLibrary,
      "https://threejs.org",
      _.threeJs,
    ),
    StackItem(
      "qrcode-generator",
      StackGroup.WebLibrary,
      "https://github.com/kazuhikoarase/qrcode-generator",
      _.qrcodeGenerator,
    ),
    StackItem(
      "Gochi Hand",
      StackGroup.WebLibrary,
      "https://github.com/huertatipografica/gochi-hand",
      _.gochiHand,
    ),
    StackItem(
      "Gaegu",
      StackGroup.WebLibrary,
      "https://fonts.google.com/specimen/Gaegu",
      _.gaegu,
    ),
    StackItem(
      "Playpen Sans",
      StackGroup.WebLibrary,
      "https://github.com/TypeTogether/Playpen-Sans",
      _.playpenSans,
    ),
    StackItem(
      "Noto Serif",
      StackGroup.WebLibrary,
      "https://fonts.google.com/noto",
      _.notoSerif,
    ),
    StackItem(
      "Klee One",
      StackGroup.WebLibrary,
      "https://github.com/fontworks-fonts/Klee",
      _.kleeOne,
    ),
    StackItem(
      "LXGW WenKai TC",
      StackGroup.WebLibrary,
      "https://github.com/lxgw/LxgwWenkaiTC",
      _.wenkai,
    ),
    StackItem(
      "Padauk",
      StackGroup.WebLibrary,
      "https://software.sil.org/padauk/",
      _.padauk,
    ),
    StackItem(
      "Kavivanar",
      StackGroup.WebLibrary,
      "https://fonts.google.com/specimen/Kavivanar",
      _.kavivanar,
    ),
    StackItem(
      "Lakki Reddy",
      StackGroup.WebLibrary,
      "https://fonts.google.com/specimen/Lakki+Reddy",
      _.lakkiReddy,
    ),
    StackItem(
      "Chilanka",
      StackGroup.WebLibrary,
      "https://gitlab.com/smc/fonts/chilanka",
      _.chilanka,
    ),
  )

  /** The items of each group, in the order of [[StackGroup.all]]. */
  val byGroup: List[(StackGroup, List[StackItem])] =
    StackGroup.all.map(group => (group, all.filter(_.group === group)))
}
