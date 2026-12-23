package kevinlee.xmas.site

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}

/** A group in the list of what builds this site. The order is the order in the pop-up. */
enum StackGroup(val code: String, val label: String) derives Eq, Show {
  case Language extends StackGroup("language", "Languages")
  case ScalaLibrary extends StackGroup("scala-library", "Scala libraries")
  case Test extends StackGroup("test", "Tests")
  case BuildTool extends StackGroup("build-tool", "Build tools")
  case WebLibrary extends StackGroup("web-library", "JavaScript libraries and fonts")
}

object StackGroup {
  val all: List[StackGroup] = StackGroup.values.toList
}

/** One language, library, tool or font that builds this site. `link` is its website, or its GitHub
  * repository when it has no website. `about` tells what the site uses it for.
  */
final case class StackItem(name: String, group: StackGroup, link: String, about: String) derives Eq, Show {

  /** The host and the path of the link, with no scheme and no `www.`, so that the visitor sees where it goes. */
  def host: String = link.stripPrefix("https://").stripPrefix("www.").stripSuffix("/")
}

/** Scala 3 and the libraries and tools that build this site. The order is the order in the pop-up.
  * When `project/ProjectInfo.scala`, `project/plugins.sbt` or `package.json` gets a new library, add it here too.
  */
object BuiltWith {

  val all: List[StackItem] = List(
    StackItem(
      "Scala 3",
      StackGroup.Language,
      "https://www.scala-lang.org",
      "The language of all the code of the site",
    ),
    StackItem(
      "Scala.js",
      StackGroup.Language,
      "https://www.scala-js.org",
      "Compiles the Scala code to JavaScript for the browser",
    ),
    StackItem(
      "Tyrian",
      StackGroup.ScalaLibrary,
      "https://tyrian.indigoengine.io",
      "Elm-style framework for the pages and the state of the app",
    ),
    StackItem(
      "Cats",
      StackGroup.ScalaLibrary,
      "https://typelevel.org/cats/",
      "Type classes for functional programming",
    ),
    StackItem(
      "Cats Effect",
      StackGroup.ScalaLibrary,
      "https://typelevel.org/cats-effect/",
      "IO for the effects: the room, the music and the storage",
    ),
    StackItem(
      "Kittens",
      StackGroup.ScalaLibrary,
      "https://github.com/typelevel/kittens",
      "Derives the type classes of Cats",
    ),
    StackItem(
      "Circe",
      StackGroup.ScalaLibrary,
      "https://circe.github.io/circe/",
      "Writes and reads the JSON in the link of a gift",
    ),
    StackItem(
      "refined4s",
      StackGroup.ScalaLibrary,
      "https://refined4s.kevinly.dev",
      "Refined types, for example for the names",
    ),
    StackItem(
      "scala-js-dom",
      StackGroup.ScalaLibrary,
      "https://scala-js.github.io/scala-js-dom/",
      "Types for the browser API",
    ),
    StackItem(
      "Hedgehog",
      StackGroup.Test,
      "https://hedgehogqa.github.io/scala-hedgehog/",
      "Property-based tests",
    ),
    StackItem(
      "sbt",
      StackGroup.BuildTool,
      "https://www.scala-sbt.org",
      "Builds and tests the Scala code",
    ),
    StackItem(
      "ScalablyTyped",
      StackGroup.BuildTool,
      "https://scalablytyped.org",
      "Makes the Scala types of three.js from its TypeScript types",
    ),
    StackItem(
      "sbt-crossproject",
      StackGroup.BuildTool,
      "https://github.com/portable-scala/sbt-crossproject",
      "Builds the shared code for the JVM and for Scala.js",
    ),
    StackItem(
      "sbt-devoops",
      StackGroup.BuildTool,
      "https://sbt-devoops.kevinly.dev",
      "sbt settings for Scala and GitHub",
    ),
    StackItem(
      "sbt-github-pages",
      StackGroup.BuildTool,
      "https://sbt-github-pages.kevinly.dev",
      "Publishes the site to GitHub Pages",
    ),
    StackItem(
      "Scalafmt",
      StackGroup.BuildTool,
      "https://scalameta.org/scalafmt/",
      "Formats the Scala code",
    ),
    StackItem(
      "Scalafix",
      StackGroup.BuildTool,
      "https://scalacenter.github.io/scalafix/",
      "Lint rules and refactoring of the Scala code",
    ),
    StackItem(
      "Vite",
      StackGroup.BuildTool,
      "https://vite.dev",
      "Bundles the JavaScript, the styles and the assets",
    ),
    StackItem(
      "vite-plugin-scalajs",
      StackGroup.BuildTool,
      "https://github.com/scala-js/vite-plugin-scalajs",
      "Connects Vite to the Scala.js output",
    ),
    StackItem(
      "TypeScript",
      StackGroup.BuildTool,
      "https://www.typescriptlang.org",
      "Reads the type declarations for ScalablyTyped",
    ),
    StackItem(
      "three.js",
      StackGroup.WebLibrary,
      "https://threejs.org",
      "The 3D living room and the letters",
    ),
    StackItem(
      "qrcode-generator",
      StackGroup.WebLibrary,
      "https://github.com/kazuhikoarase/qrcode-generator",
      "The QR code of the link",
    ),
    StackItem(
      "Gochi Hand",
      StackGroup.WebLibrary,
      "https://github.com/huertatipografica/gochi-hand",
      "The font of the hand-written texts",
    ),
    StackItem(
      "Gaegu",
      StackGroup.WebLibrary,
      "https://fonts.google.com/specimen/Gaegu",
      "The font of the hand-written Korean names",
    ),
  )

  /** The items of each group, in the order of [[StackGroup.all]]. */
  val byGroup: List[(StackGroup, List[StackItem])] =
    StackGroup.all.map(group => (group, all.filter(_.group === group)))
}
