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

/** The picture of an item. `file` is in the folder `static/public/assets`, and `logos/sources.txt` there tells where each
  * picture comes from. An item with no logo of its own has the logo of its parent project. A font with no logo
  * has one of its letters, and a library with no logo has `Code`.
  */
enum StackLogo(val file: String) {
  case GitHub extends StackLogo("logos/github.svg")
  case Scala extends StackLogo("scala-logo.svg")
  case ScalaJs extends StackLogo("logos/scala-js.svg")
  case Tyrian extends StackLogo("logos/tyrian.png")
  case Cats extends StackLogo("logos/cats.svg")
  case CatsEffect extends StackLogo("logos/cats-effect.svg")
  case Typelevel extends StackLogo("logos/typelevel.svg")
  case Circe extends StackLogo("logos/circe.png")
  case Refined4s extends StackLogo("logos/refined4s.png")
  case Hedgehog extends StackLogo("logos/hedgehog.png")
  case Sbt extends StackLogo("logos/sbt.svg")
  case ScalablyTyped extends StackLogo("logos/scalablytyped.svg")
  case Code extends StackLogo("logos/code.svg")
  case SbtDevoops extends StackLogo("logos/sbt-devoops.png")
  case SbtGithubPages extends StackLogo("logos/sbt-github-pages.png")
  case Scalameta extends StackLogo("logos/scalameta.png")
  case Scalafix extends StackLogo("logos/scalafix.png")
  case Vite extends StackLogo("logos/vite.svg")
  case TypeScript extends StackLogo("logos/typescript.svg")
  case ThreeJs extends StackLogo("logos/three-js.svg")
  case GochiHand extends StackLogo("logos/gochi-hand.svg")
  case Gaegu extends StackLogo("logos/gaegu.svg")
  case PlaypenSans extends StackLogo("logos/playpen-sans.svg")
  case NotoSerif extends StackLogo("logos/noto-serif.svg")
  case KleeOne extends StackLogo("logos/klee-one.svg")
  case Wenkai extends StackLogo("logos/lxgw-wenkai-tc.svg")
  case Padauk extends StackLogo("logos/padauk.png")
  case Kavivanar extends StackLogo("logos/kavivanar.svg")
  case LakkiReddy extends StackLogo("logos/lakki-reddy.svg")
  case Chilanka extends StackLogo("logos/chilanka.svg")

  /** The path of the picture, relative to the site root. */
  def path: String = "assets/" + file
}

object StackLogo {
  val all: List[StackLogo] = StackLogo.values.toList
}

/** One language, library, tool or font that builds this site. `link` is its website, or its GitHub
  * repository when it has no website. `about` takes what the site uses it for from the texts of
  * the site.
  */
final case class StackItem(
  name: String,
  group: StackGroup,
  link: String,
  logo: StackLogo,
  about: SiteTexts.Libraries => String,
)

object StackItem {
  extension (item: StackItem) {

    /** The host and the path of the link, with no scheme and no `www.`, so that the visitor sees where it goes. */
    def host: String = item.link.stripPrefix("https://").stripPrefix("www.").stripSuffix("/")
  }
}

/** Scala 3 and the libraries and tools that build this site. The order is the order in the pop-up.
  * When `project/ProjectInfo.scala`, `project/plugins.sbt` or `package.json` gets a new library, add it here too, with its logo and
  * its text in each language file that has the texts of the site.
  */
object BuiltWith {

  /** The names on the badge. They are the same in each language. */
  val Stack: String = "Scala 3 · Scala.js · Tyrian"

  val all: List[StackItem] = List(
    StackItem(
      "Scala 3",
      StackGroup.Language,
      "https://www.scala-lang.org",
      StackLogo.Scala,
      _.scala3,
    ),
    StackItem(
      "Scala.js",
      StackGroup.Language,
      "https://www.scala-js.org",
      StackLogo.ScalaJs,
      _.scalaJs,
    ),
    StackItem(
      "Tyrian",
      StackGroup.ScalaLibrary,
      "https://tyrian.indigoengine.io",
      StackLogo.Tyrian,
      _.tyrian,
    ),
    StackItem(
      "Cats",
      StackGroup.ScalaLibrary,
      "https://typelevel.org/cats/",
      StackLogo.Cats,
      _.cats,
    ),
    StackItem(
      "Cats Effect",
      StackGroup.ScalaLibrary,
      "https://typelevel.org/cats-effect/",
      StackLogo.CatsEffect,
      _.catsEffect,
    ),
    StackItem(
      "Kittens",
      StackGroup.ScalaLibrary,
      "https://github.com/typelevel/kittens",
      StackLogo.Typelevel,
      _.kittens,
    ),
    StackItem(
      "Circe",
      StackGroup.ScalaLibrary,
      "https://circe.github.io/circe/",
      StackLogo.Circe,
      _.circe,
    ),
    StackItem(
      "refined4s",
      StackGroup.ScalaLibrary,
      "https://refined4s.kevinly.dev",
      StackLogo.Refined4s,
      _.refined4s,
    ),
    StackItem(
      "scala-js-dom",
      StackGroup.ScalaLibrary,
      "https://scala-js.github.io/scala-js-dom/",
      StackLogo.ScalaJs,
      _.scalaJsDom,
    ),
    StackItem(
      "Hedgehog",
      StackGroup.Test,
      "https://hedgehogqa.github.io/scala-hedgehog/",
      StackLogo.Hedgehog,
      _.hedgehog,
    ),
    StackItem(
      "sbt",
      StackGroup.BuildTool,
      "https://www.scala-sbt.org",
      StackLogo.Sbt,
      _.sbt,
    ),
    StackItem(
      "ScalablyTyped",
      StackGroup.BuildTool,
      "https://scalablytyped.org",
      StackLogo.ScalablyTyped,
      _.scalablyTyped,
    ),
    StackItem(
      "sbt-crossproject",
      StackGroup.BuildTool,
      "https://github.com/portable-scala/sbt-crossproject",
      StackLogo.Code,
      _.sbtCrossproject,
    ),
    StackItem(
      "sbt-devoops",
      StackGroup.BuildTool,
      "https://sbt-devoops.kevinly.dev",
      StackLogo.SbtDevoops,
      _.sbtDevoops,
    ),
    StackItem(
      "sbt-github-pages",
      StackGroup.BuildTool,
      "https://sbt-github-pages.kevinly.dev",
      StackLogo.SbtGithubPages,
      _.sbtGithubPages,
    ),
    StackItem(
      "Scalafmt",
      StackGroup.BuildTool,
      "https://scalameta.org/scalafmt/",
      StackLogo.Scalameta,
      _.scalafmt,
    ),
    StackItem(
      "Scalafix",
      StackGroup.BuildTool,
      "https://scalacenter.github.io/scalafix/",
      StackLogo.Scalafix,
      _.scalafix,
    ),
    StackItem(
      "Vite",
      StackGroup.BuildTool,
      "https://vite.dev",
      StackLogo.Vite,
      _.vite,
    ),
    StackItem(
      "vite-plugin-scalajs",
      StackGroup.BuildTool,
      "https://github.com/scala-js/vite-plugin-scalajs",
      StackLogo.ScalaJs,
      _.vitePluginScalajs,
    ),
    StackItem(
      "TypeScript",
      StackGroup.BuildTool,
      "https://www.typescriptlang.org",
      StackLogo.TypeScript,
      _.typescript,
    ),
    StackItem(
      "three.js",
      StackGroup.WebLibrary,
      "https://threejs.org",
      StackLogo.ThreeJs,
      _.threeJs,
    ),
    StackItem(
      "qrcode-generator",
      StackGroup.WebLibrary,
      "https://github.com/kazuhikoarase/qrcode-generator",
      StackLogo.Code,
      _.qrcodeGenerator,
    ),
    StackItem(
      "Gochi Hand",
      StackGroup.WebLibrary,
      "https://github.com/huertatipografica/gochi-hand",
      StackLogo.GochiHand,
      _.gochiHand,
    ),
    StackItem(
      "Gaegu",
      StackGroup.WebLibrary,
      "https://fonts.google.com/specimen/Gaegu",
      StackLogo.Gaegu,
      _.gaegu,
    ),
    StackItem(
      "Playpen Sans",
      StackGroup.WebLibrary,
      "https://github.com/TypeTogether/Playpen-Sans",
      StackLogo.PlaypenSans,
      _.playpenSans,
    ),
    StackItem(
      "Noto Serif",
      StackGroup.WebLibrary,
      "https://fonts.google.com/noto",
      StackLogo.NotoSerif,
      _.notoSerif,
    ),
    StackItem(
      "Klee One",
      StackGroup.WebLibrary,
      "https://github.com/fontworks-fonts/Klee",
      StackLogo.KleeOne,
      _.kleeOne,
    ),
    StackItem(
      "LXGW WenKai TC",
      StackGroup.WebLibrary,
      "https://github.com/lxgw/LxgwWenkaiTC",
      StackLogo.Wenkai,
      _.wenkai,
    ),
    StackItem(
      "Padauk",
      StackGroup.WebLibrary,
      "https://software.sil.org/padauk/",
      StackLogo.Padauk,
      _.padauk,
    ),
    StackItem(
      "Kavivanar",
      StackGroup.WebLibrary,
      "https://fonts.google.com/specimen/Kavivanar",
      StackLogo.Kavivanar,
      _.kavivanar,
    ),
    StackItem(
      "Lakki Reddy",
      StackGroup.WebLibrary,
      "https://fonts.google.com/specimen/Lakki+Reddy",
      StackLogo.LakkiReddy,
      _.lakkiReddy,
    ),
    StackItem(
      "Chilanka",
      StackGroup.WebLibrary,
      "https://gitlab.com/smc/fonts/chilanka",
      StackLogo.Chilanka,
      _.chilanka,
    ),
  )

  /** The items of each group, in the order of [[StackGroup.all]]. */
  val byGroup: List[(StackGroup, List[StackItem])] =
    StackGroup.all.map(group => (group, all.filter(_.group === group)))
}
