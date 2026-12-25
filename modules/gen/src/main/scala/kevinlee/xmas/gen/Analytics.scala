package kevinlee.xmas.gen

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import cats.syntax.all.*
import kevinlee.xmas.site.Site
import refined4s.*
import refined4s.modules.cats.derivation.*

/** Google Analytics 4 for the site: the IDs of the GA4 properties that get the page views.
  *
  * The IDs come from the environment variable [[SettingName]], which the deploy workflow sets from a secret. With no
  * IDs, the page has no Google tag, so a local build sends nothing.
  *
  * The page loads the Google tag with the first ID and configures each ID with `send_page_view: false`. The web app
  * sends each page view itself, because the real address and the real title of a gift have the names of people.
  */
final case class Analytics(ids: NonEmptyList[Analytics.MeasurementId]) derives Eq

object Analytics {

  /** The environment variable with the IDs, separated by commas. */
  val SettingName: String = "GA_TRACKING_ID"

  val LoaderUrl: String = "https://www.googletagmanager.com/gtag/js"

  /** The Measurement ID of a GA4 web data stream, for example `G-ABC123`. */
  type MeasurementId = MeasurementId.Type
  object MeasurementId extends InlinedRefined[String], CatsEqShow[String] {

    override def invalidReason(a: String): String =
      expectedMessage("G- and then upper-case letters and digits, for example `G-ABC123`")

    override def predicate(a: String): Boolean = AnalyticsMacros.isValid(a)

    override inline def inlinedExpectedValue = "G- and then upper-case letters and digits, for example `G-ABC123`"

    override inline def inlinedPredicate(inline a: String): Boolean =
      ${ AnalyticsMacros.isValidLiteral('a) }
  }

  /** The IDs in the value of [[SettingName]]. No value, or a value with no IDs, gives no analytics. Any ID that is not
    * valid stops the build, so that a wrong secret does not publish a site that sends nothing.
    */
  def fromSetting(setting: Option[String]): Either[GenError, Option[Analytics]] = {
    val values           = setting.toList.flatMap(_.split(',').toList).map(_.trim).filter(_.nonEmpty)
    val (invalid, valid) = values.partitionMap(value => MeasurementId.from(value).leftMap(_ => value))
    NonEmptyList
      .fromList(invalid)
      .fold(NonEmptyList.fromList(valid).map(Analytics(_)).asRight[GenError])(errors =>
        GenError.InvalidMeasurementIds(errors.toList).asLeft[Option[Analytics]]
      )
  }

  extension (analytics: Analytics) {

    /** The address of the Google tag. Google says to load it one time, with the first ID. */
    def loaderSrc: String = s"$LoaderUrl?id=${analytics.ids.head.value}"

    /** Gives the IDs to the web app, starts the Google tag and configures each ID. Each ID has only `G-`, letters and
      * digits, so it needs no escape in the script.
      */
    def configScript: String = scriptWith(Nil)

    /** The same for the page of a gift, whose query can have the names. The Google tag can send an event by itself when
      * it starts, so it first gets the address with no query.
      */
    def giftConfigScript: String =
      scriptWith(List("""gtag("set", { page_location: location.origin + location.pathname });"""))

    private def scriptWith(commands: List[String]): String =
      (
        List(
          analytics
            .ids
            .toList
            .map(id => s""""${id.value}"""")
            .mkString(s"window.${Site.MeasurementIds} = [", ", ", "];"),
          "window.dataLayer = window.dataLayer || [];",
          "function gtag() { dataLayer.push(arguments); }",
          """gtag("js", new Date());""",
        ) ++ commands ++ analytics
          .ids
          .toList
          .map(id => s"""gtag("config", "${id.value}", { send_page_view: false });""")
      ).mkString("\n")
  }
}
