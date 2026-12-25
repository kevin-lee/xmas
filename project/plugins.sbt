// ScalablyTyped's ts library needs scala-parser-combinators 2.4.0 while sbt's zinc pins 1.1.2;
// they never interact, so relax the eviction check for this module on the plugin classpath.
ThisBuild / libraryDependencySchemes += "org.scala-lang.modules" %% "scala-parser-combinators" % VersionScheme.Always

addSbtPlugin("org.scala-js" % "sbt-scalajs" % "1.23.0")

addSbtPlugin("org.portable-scala" % "sbt-scalajs-crossproject" % "1.4.0")

addSbtPlugin("io.kevinlee.scalablytyped" % "sbt-converter" % "1.0.0-beta46")

addSbtPlugin("io.kevinlee" % "sbt-github-pages" % "0.22.0")

val SbtDevOopsVersion = "3.9.1"

addSbtPlugin("io.kevinlee" % "sbt-devoops-scala"     % SbtDevOopsVersion)
addSbtPlugin("io.kevinlee" % "sbt-devoops-github"    % SbtDevOopsVersion)
addSbtPlugin("io.kevinlee" % "sbt-devoops-sbt-extra" % SbtDevOopsVersion)
addSbtPlugin("io.kevinlee" % "sbt-devoops-starter"   % SbtDevOopsVersion)

addSbtPlugin("org.scalameta" % "sbt-scalafmt" % "2.6.2")

addSbtPlugin("ch.epfl.scala" % "sbt-scalafix" % "0.14.10")
