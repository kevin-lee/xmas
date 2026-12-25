import ProjectInfo.*
import org.scalajs.linker.interface.ModuleSplitStyle

ThisBuild / scalaVersion := props.ProjectScalaVersion
ThisBuild / organization := "io.kevinlee"
ThisBuild / scalacOptions ++= List("-deprecation", "-feature", "-unchecked", "-Wunused:all", "-Wvalue-discard")
// Each `Eq` and `Show` that kittens derives inlines code with a `@nowarn` that suppresses no warning
// here. Scala then warns with no source position, and `-Werror` fails the build. So this message is silent.
ThisBuild / scalacOptions += "-Wconf:msg=@nowarn annotation does not suppress any warnings:s"

lazy val testDeps = Def.setting(
  libs.tests.munit.value :: libs.tests.hedgehogLibs.value
)

/* Checks the language files in the folder `i18n`, and writes the Scala code of the languages for `core`. */
lazy val languages = project
  .in(file("modules/languages"))
  .settings(
    name := "languages",
    libraryDependencies ++= List(
      libs.catsCore.value,
      libs.kittens.value,
      libs.circeCore.value,
      libs.circeParser.value,
    ) ++ testDeps.value,
    testFrameworks += TestFramework("hedgehog.sbt.Framework"),
  )

// Runs again only when a language file or the generator changes. An error in a language file stops the build.
lazy val generateLanguages = Def.task {
  given FileConverter = fileConverter.value

  val folder    = (ThisBuild / baseDirectory).value / "i18n"
  val target    = (Compile / sourceManaged).value / "kevinlee" / "xmas" / "i18n" / "Languages.scala"
  val classpath = (languages / Compile / fullClasspath).value.files
  val runner    = (languages / Compile / run / Keys.runner).value
  val log       = streams.value.log
  val generate  = FileFunction.cached(streams.value.cacheDirectory / "languages", FileInfo.hash, FileInfo.exists) { _ =>
    runner
      .run("kevinlee.xmas.languages.GenerateLanguages", classpath, List(folder.getPath, target.getPath), log)
      .get
    Set(target)
  }
  val generator = (languages / Compile / classDirectory).value
  generate(((folder ** "*.json") +++ (generator ** "*.class")).get().toSet).toSeq
}

// The pure logic. The tests run on the JVM and in Node.js, because the browser runs the Scala.js build.
lazy val core = crossProject(JSPlatform, JVMPlatform)
  .withoutSuffixFor(JVMPlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/core"))
  .settings(
    name := "core",
    libraryDependencies ++= List(
      libs.catsCore.value,
      libs.kittens.value,
      libs.circeCore.value,
      libs.circeParser.value,
      libs.refined4sCore.value,
      libs.refined4sCats.value,
    ) ++ testDeps.value,
    Compile / sourceGenerators += generateLanguages.taskValue,
    testFrameworks += TestFramework("hedgehog.sbt.Framework"),
  )
  .jvmSettings(
    // The tests that compare the code with the libraries of Java.
    Test / unmanagedSourceDirectories += (ThisBuild / baseDirectory).value / "modules/core/src/test/scala-jvm"
  )

lazy val web = project
  .in(file("modules/web"))
  .enablePlugins(ScalaJSPlugin, ScalablyTypedConverterExternalNpmPlugin)
  .dependsOn(core.js)
  .settings(
    name := "web",
    // `derives` in `Effect` inlines one step for each case, and the default limit of 32 is not sufficient.
    scalacOptions += "-Xmax-inlines:64",
    scalaJSUseMainModuleInitializer := true,
    Compile / mainClass := Some("kevinlee.xmas.Main"),
    // The tests run in Node.js with no page. They do not start the application, so the test
    // bundle does not load three.js and the scene.
    Test / scalaJSUseMainModuleInitializer := false,
    scalaJSLinkerConfig ~= {
      _.withModuleKind(ModuleKind.ESModule)
        .withModuleSplitStyle(ModuleSplitStyle.SmallModulesFor(List("kevinlee.xmas")))
    },
    externalNpm := (ThisBuild / baseDirectory).value,
    stIgnore := List(
      "@fontsource/gochi-hand",
      "@fontsource/gaegu",
      "@fontsource/playpen-sans",
      "@fontsource/noto-serif-georgian",
      "@fontsource/noto-serif-armenian",
      "@fontsource/klee-one",
      "@fontsource/lxgw-wenkai-tc",
      "@fontsource/playpen-sans-thai",
      "@fontsource/noto-serif-lao",
      "@fontsource/noto-serif-khmer",
      "@fontsource/padauk",
      "@fontsource/playpen-sans-deva",
      "@fontsource/playpen-sans-arabic",
      "@fontsource/playpen-sans-hebrew",
      "@fontsource/kavivanar",
      "@fontsource/lakki-reddy",
      "@fontsource/chilanka",
      "@fontsource/noto-serif-bengali",
      "@fontsource/noto-serif-kannada",
      "@fontsource/noto-serif-gujarati",
      "@fontsource/noto-serif-gurmukhi",
      "@fontsource/noto-serif-sinhala",
      "qrcode-generator",
    ),
    libraryDependencies ++= List(
      libs.tyrianIo.value,
      libs.catsEffect.value,
      libs.scalaJsDom.value,
    ) ++ testDeps.value,
    testFrameworks += TestFramework("hedgehog.sbt.Framework"),
  )

/* Writes `index.html` on the JVM, with the Google tag when `GA_TRACKING_ID` is set (see `GenerateSite`). */
lazy val gen = project
  .in(file("modules/gen"))
  .dependsOn(core.jvm)
  .settings(
    name := "gen",
    libraryDependencies ++= libs.tyrianTags.value :: testDeps.value,
    testFrameworks += TestFramework("hedgehog.sbt.Framework"),
    Compile / mainClass := Some("kevinlee.xmas.gen.GenerateSite"),
    // `gen/run` runs in its own JVM, in the root folder of the repository, so it writes `index.html` there.
    Compile / run / fork := true,
    Compile / run / baseDirectory := (ThisBuild / baseDirectory).value,
  )

lazy val root = project
  .in(file("."))
  .enablePlugins(GitHubPagesPlugin)
  .aggregate(languages, core.jvm, core.js, web, gen)
  .settings(
    name := props.RepoName,
    gitHubPagesOrgName := props.GitHubUsername,
    gitHubPagesRepoName := props.RepoName,
    gitHubPagesSiteDir := baseDirectory.value / "dist",
    // GitHub can time out (422) on one "create a tree" request with many files, so the plugin uses smaller requests.
    gitHubPagesPublishTreeBatchMaxEntries := 50,
  )
