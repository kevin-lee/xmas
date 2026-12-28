import devoops.DevOopsGitHubPlugin.autoImport.*
import org.scalajs.linker.interface.ModuleSplitStyle

import sbt.*
import devoops.DevOopsGitHubPlugin.autoImport.findRepoOrgAndName

object ProjectInfo {

  object props {

    private val gitHubRepo = findRepoOrgAndName

    val GitHubUsername: String = gitHubRepo.fold("kevin-lee")(_.orgToString)
    val RepoName: String       = gitHubRepo.fold("xmas")(_.nameToString)

    val ProjectScalaVersion = "3.9.0"

    val CatsVersion = "2.13.0"

    val CatsEffectVersion = "3.7.1"

    val KittensVersion = "3.5.0"

    val CirceVersion = "0.14.17"

    val Refined4sVersion = "1.21.0"

    val TyrianVersion = "0.30.0-M6"

    val ScalaJsDomVersion = "2.8.1"

    val HedgehogVersion = "0.16.0"

    val MunitVersion = "1.3.7"

  }

  object libs {

    lazy val catsCore   = Def.setting("org.typelevel" %% "cats-core" % props.CatsVersion)
    lazy val catsEffect = Def.setting("org.typelevel" %% "cats-effect" % props.CatsEffectVersion)

    lazy val kittens = Def.setting("org.typelevel" %% "kittens" % props.KittensVersion)

    lazy val circeCore   = Def.setting("io.circe" %% "circe-core" % props.CirceVersion)
    lazy val circeParser = Def.setting("io.circe" %% "circe-parser" % props.CirceVersion)

    lazy val refined4sCore  = Def.setting("io.kevinlee" %% "refined4s-core" % props.Refined4sVersion)
    lazy val refined4sCats  = Def.setting("io.kevinlee" %% "refined4s-cats" % props.Refined4sVersion)

    lazy val tyrianIo   = Def.setting("io.indigoengine" %% "tyrian-io" % props.TyrianVersion)

    /* The HTML tags of Tyrian. On the JVM, `gen` renders `index.html` with them. */
    lazy val tyrianTags = Def.setting("io.indigoengine" %% "tyrian-tags" % props.TyrianVersion)

    lazy val scalaJsDom = Def.setting("org.scala-js" %% "scalajs-dom" % props.ScalaJsDomVersion)

    object tests {
      lazy val munit = Def.setting("org.scalameta" %% "munit" % props.MunitVersion % Test)

      lazy val hedgehogCore   = Def.setting("qa.hedgehog" %% "hedgehog-core" % props.HedgehogVersion % Test)
      lazy val hedgehogRunner = Def.setting("qa.hedgehog" %% "hedgehog-runner" % props.HedgehogVersion % Test)
      lazy val hedgehogSbt    = Def.setting("qa.hedgehog" %% "hedgehog-sbt" % props.HedgehogVersion % Test)

      lazy val hedgehogLibs = Def.setting(
        List(
          hedgehogCore.value,
          hedgehogRunner.value,
          hedgehogSbt.value,
        )
      )
    }
  }
}
