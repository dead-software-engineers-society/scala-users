package scalausers.model

import refined4s.*
import refined4s.modules.cats.derivation.*
import refined4s.modules.circe.derivation.*

/** An ISO 3166-1 alpha-2 country code in lower case, for example `au`.
  *
  * The type checks only the shape. `CountriesSpec` in the `gen` module checks each code of the data file
  * against the ISO list of the JDK.
  */
type CountryCode = CountryCode.Type

object CountryCode extends Refined[String], CirceRefinedCodec[String], CatsEqShow[String] {

  override def invalidReason(a: String): String =
    expectedMessage("an ISO 3166-1 alpha-2 country code in lower case, for example `au`")

  override def predicate(a: String): Boolean =
    a.matches("[a-z]{2}")
}

/** A URL that uses `https` and has a host with a dot. */
type HttpsUrl = HttpsUrl.Type

object HttpsUrl extends Refined[String], CirceRefinedCodec[String], CatsEqShow[String] {

  override def invalidReason(a: String): String =
    expectedMessage("a URL that starts with https://, has a host and has no white space")

  override def predicate(a: String): Boolean =
    a.matches("""https://[^\s/?#.]+(\.[^\s/?#.]+)+([/?#]\S*)?""")
}

private[model] object Text {

  /** Not empty, and no white space at the start or at the end. */
  def isTrimmedNonEmpty(a: String): Boolean =
    a.nonEmpty && !a.charAt(0).isWhitespace && !a.charAt(a.length - 1).isWhitespace

  val Expected: String = "a text that is not empty and has no white space at the start or at the end"
}

type CompanyName = CompanyName.Type

object CompanyName extends Refined[String], CirceRefinedCodec[String], CatsEqShow[String] {
  override def invalidReason(a: String): String = expectedMessage(Text.Expected)
  override def predicate(a: String): Boolean    = Text.isTrimmedNonEmpty(a)
}

type City = City.Type

object City extends Refined[String], CirceRefinedCodec[String], CatsEqShow[String] {
  override def invalidReason(a: String): String = expectedMessage(Text.Expected)
  override def predicate(a: String): Boolean    = Text.isTrimmedNonEmpty(a)
}

/** What the company uses Scala for, as one short text. */
type ScalaUse = ScalaUse.Type

object ScalaUse extends Refined[String], CirceRefinedCodec[String], CatsEqShow[String] {
  override def invalidReason(a: String): String = expectedMessage(Text.Expected)
  override def predicate(a: String): Boolean    = Text.isTrimmedNonEmpty(a)
}

type CountryName = CountryName.Type

object CountryName extends Refined[String], CirceRefinedCodec[String], CatsEqShow[String] {
  override def invalidReason(a: String): String = expectedMessage(Text.Expected)
  override def predicate(a: String): Boolean    = Text.isTrimmedNonEmpty(a)
}

type Latitude = Latitude.Type

object Latitude extends Refined[Double], CirceRefinedCodec[Double], CatsEqShow[Double] {
  override def invalidReason(a: Double): String = expectedMessage("a latitude from -90 to 90")
  override def predicate(a: Double): Boolean    = a >= -90.0 && a <= 90.0
}

type Longitude = Longitude.Type

object Longitude extends Refined[Double], CirceRefinedCodec[Double], CatsEqShow[Double] {
  override def invalidReason(a: Double): String = expectedMessage("a longitude from -180 to 180")
  override def predicate(a: Double): Boolean    = a >= -180.0 && a <= 180.0
}
