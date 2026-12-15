package scalausers.gen

import extras.render.syntax.*
import scalausers.model.Country

import java.nio.file.Path

/** A reason why [[GenerateSite]] cannot write the site. [[GenError.message]] is the text for the person who runs it. */
enum GenError {

  /** The data file is not valid YAML. */
  case InvalidYaml(reason: String)

  /** The data file is valid YAML, but it does not follow the rules of the data. */
  case InvalidData(reason: String)

  /** The data file is not on the class path. */
  case MissingResource(path: String)

  case UnreadableResource(path: String, reason: String)

  /** `source` has no flag file for these countries. */
  case MissingFlags(source: Path, codes: List[Country.Code])

  case FlagCopyFailed(target: Path, reason: String)

  case WriteFailed(path: Path, reason: String)

  /** The environment variable [[Analytics.SettingName]] has values that are not GA4 Measurement IDs. */
  case InvalidMeasurementIds(values: List[String])
}

object GenError {

  def message(error: GenError): String = error match {
    case GenError.InvalidYaml(reason) =>
      s"The data file is not valid YAML: $reason"
    case GenError.InvalidData(reason) =>
      s"The data file is not valid: $reason"
    case GenError.MissingResource(path) =>
      s"The data file $path is not on the class path."
    case GenError.UnreadableResource(path, reason) =>
      s"Cannot read $path: $reason"
    case GenError.MissingFlags(source, codes) =>
      s"No flag file in ${source.toString} for: ${codes.map(_.render).mkString(", ")}. " +
        "Run `npm install` first, which installs the package `flag-icons`. " +
        "If the package has no flag for a country code, the code is not valid."
    case GenError.FlagCopyFailed(target, reason) =>
      s"Cannot copy the flags to ${target.toString}: $reason"
    case GenError.WriteFailed(path, reason) =>
      s"Cannot write ${path.toString}: $reason"
    case GenError.InvalidMeasurementIds(values) =>
      s"${Analytics.SettingName} has IDs that are not GA4 Measurement IDs (G- and then upper-case letters and digits): " +
        s"${values.mkString(", ")}. Remove ${Analytics.SettingName} to build the site with no analytics."
  }
}
