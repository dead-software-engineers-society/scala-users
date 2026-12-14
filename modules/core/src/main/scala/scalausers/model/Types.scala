package scalausers.model

import cats.syntax.all.*
import refined4s.*
import refined4s.modules.cats.derivation.*
import refined4s.modules.circe.derivation.*
import refined4s.modules.circe.derivation.types.all.given
import refined4s.types.all.*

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

/** A URI that uses `https` and has a host with a dot, for example `https://example.org/a`. */
type HttpsUrl = HttpsUrl.Type

object HttpsUrl extends Refined[Uri], CirceRefinedCodec[Uri], CatsEqShow[Uri] {

  override def invalidReason(a: Uri): String =
    expectedMessage("a URI that starts with https:// and has a host with a dot")

  /** The labels of the host are the parts between the dots. Each one must have at least one character. */
  override def predicate(a: Uri): Boolean = {
    val uri = a.toURI
    Option(uri.getScheme).exists(_ === "https") &&
    Option(uri.getHost).exists { host =>
      val labels = host.split('.').toList
      labels.length >= 2 && labels.forall(_.nonEmpty) && !host.endsWith(".")
    }
  }
}

private[model] object Text {

  /** No white space at the start or at the end. [[NonBlankString]] already makes sure that the text is not empty. */
  def isTrimmed(a: NonBlankString): Boolean =
    !a.value.charAt(0).isWhitespace && !a.value.charAt(a.value.length - 1).isWhitespace

  val Expected: String = "a text that has no white space at the start or at the end"
}

type CompanyName = CompanyName.Type

object CompanyName extends Refined[NonBlankString], CirceRefinedCodec[NonBlankString], CatsEqShow[NonBlankString] {
  override def invalidReason(a: NonBlankString): String = expectedMessage(Text.Expected)
  override def predicate(a: NonBlankString): Boolean    = Text.isTrimmed(a)
}

type City = City.Type

object City extends Refined[NonBlankString], CirceRefinedCodec[NonBlankString], CatsEqShow[NonBlankString] {
  override def invalidReason(a: NonBlankString): String = expectedMessage(Text.Expected)
  override def predicate(a: NonBlankString): Boolean    = Text.isTrimmed(a)
}

/** What the company uses Scala for, as one short text. */
type ScalaUse = ScalaUse.Type

object ScalaUse extends Refined[NonBlankString], CirceRefinedCodec[NonBlankString], CatsEqShow[NonBlankString] {
  override def invalidReason(a: NonBlankString): String = expectedMessage(Text.Expected)
  override def predicate(a: NonBlankString): Boolean    = Text.isTrimmed(a)
}

type CountryName = CountryName.Type

object CountryName extends Refined[NonBlankString], CirceRefinedCodec[NonBlankString], CatsEqShow[NonBlankString] {
  override def invalidReason(a: NonBlankString): String = expectedMessage(Text.Expected)
  override def predicate(a: NonBlankString): Boolean    = Text.isTrimmed(a)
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

/** The year of an evidence date, from [[EvidenceDate.FirstYear]] to [[EvidenceDate.LastYear]]. */
type EvidenceYear = EvidenceYear.Type

object EvidenceYear extends Refined[Int], CatsEqShow[Int] {

  override def invalidReason(a: Int): String =
    expectedMessage(s"a year from ${EvidenceDate.FirstYear.toString} to ${EvidenceDate.LastYear.toString}")

  override def predicate(a: Int): Boolean = a >= EvidenceDate.FirstYear && a <= EvidenceDate.LastYear
}

/** The month of an evidence date, from 1 (January) to 12 (December). */
type EvidenceMonth = EvidenceMonth.Type

object EvidenceMonth extends Refined[Int], CatsEqShow[Int] {
  override def invalidReason(a: Int): String = expectedMessage("a month from 1 to 12")
  override def predicate(a: Int): Boolean    = a >= 1 && a <= 12
}
