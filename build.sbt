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
    testFrameworks += TestFramework("hedgehog.sbt.Framework"),
  )

lazy val web = project
  .in(file("modules/web"))
  .enablePlugins(ScalaJSPlugin, ScalablyTypedConverterExternalNpmPlugin)
  .dependsOn(core.js)
  .settings(
    name := "web",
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
      "qrcode-generator",
    ),
    libraryDependencies ++= List(
      libs.tyrianIo.value,
      libs.catsEffect.value,
      libs.scalaJsDom.value,
    ) ++ testDeps.value,
    testFrameworks += TestFramework("hedgehog.sbt.Framework"),
  )

lazy val root = project
  .in(file("."))
  .enablePlugins(GitHubPagesPlugin)
  .aggregate(core.jvm, core.js, web)
  .settings(
    name := props.RepoName,
    gitHubPagesOrgName := props.GitHubUsername,
    gitHubPagesRepoName := props.RepoName,
    gitHubPagesSiteDir := baseDirectory.value / "dist",
    // GitHub can time out (422) on one "create a tree" request with many files, so the plugin uses smaller requests.
    gitHubPagesPublishTreeBatchMaxEntries := 50,
  )
