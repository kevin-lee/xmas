package kevinlee.xmas.gen

import cats.data.NonEmptyList
import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

object GenerateSiteSpec extends Properties {

  override def tests: List[Test] = List(
    example("with no setting, index.html has no Google tag", noSetting),
    example("with an ID, index.html has the Google tag", withId),
    example("an ID that is not valid stops the build, and index.html does not change", invalidId),
    example("a folder that is not there gives an error with the path", noFolder),
  )

  private val analytics: Analytics = Analytics(NonEmptyList.of(Analytics.MeasurementId("G-ABC123")))

  private def emptyRoot: Path = Files.createTempDirectory("xmas-gen")

  private def indexHtml(root: Path): String =
    new String(Files.readAllBytes(GenerateSite.indexHtmlUnder(root)), StandardCharsets.UTF_8)

  private def giftHtml(root: Path): String =
    new String(Files.readAllBytes(GenerateSite.giftHtmlUnder(root)), StandardCharsets.UTF_8)

  def noSetting: Result = {
    val root = emptyRoot
    Result.all(
      List(
        GenerateSite.generate(none[String], root) ==== Right(None),
        indexHtml(root) ==== IndexHtml.render(none[Analytics]),
        giftHtml(root) ==== IndexHtml.renderGift(none[Analytics]),
        GenerateSite.report(none[Analytics]) ====
          "Generated index.html with no Google Analytics, because GA_TRACKING_ID is not set.",
      )
    )
  }

  def withId: Result = {
    val root = emptyRoot
    Result.all(
      List(
        GenerateSite.generate("G-ABC123".some, root) ==== Right(Some(analytics)),
        indexHtml(root) ==== IndexHtml.render(analytics.some),
        giftHtml(root) ==== IndexHtml.renderGift(analytics.some),
        GenerateSite.report(analytics.some) ==== "Generated index.html with Google Analytics for G-ABC123.",
      )
    )
  }

  def invalidId: Result = {
    val root = emptyRoot
    val _    = GenerateSite.generate(none[String], root)
    Result.all(
      List(
        GenerateSite.generate("G-ABC123,UA-1".some, root) ==== Left(GenError.InvalidMeasurementIds(List("UA-1"))),
        indexHtml(root) ==== IndexHtml.render(none[Analytics]),
      )
    )
  }

  def noFolder: Result = {
    val root = emptyRoot.resolve("missing")
    GenerateSite.generate(none[String], root) match {
      case Left(error) =>
        val message = GenError.message(error)
        Result.assert(message.startsWith(s"Cannot write ${root.resolve("index.html").toString}: ")).log(message)
      case Right(_) => Result.failure.log("the folder is not there, so the write must fail")
    }
  }
}
