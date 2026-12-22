package kevinlee.xmas.gen

import java.nio.file.Path

/** A reason why [[GenerateSite]] cannot write the page. [[GenError.message]] is the text for the person who runs it. */
enum GenError {

  case WriteFailed(path: Path, reason: String)

  /** The environment variable [[Analytics.SettingName]] has values that are not GA4 Measurement IDs. */
  case InvalidMeasurementIds(values: List[String])
}

object GenError {

  def message(error: GenError): String = error match {
    case GenError.WriteFailed(path, reason) =>
      s"Cannot write ${path.toString}: $reason"
    case GenError.InvalidMeasurementIds(values) =>
      s"${Analytics.SettingName} has IDs that are not GA4 Measurement IDs (G- and then upper-case letters and digits): " +
        s"${values.mkString(", ")}. Remove ${Analytics.SettingName} to build the site with no analytics."
  }
}
