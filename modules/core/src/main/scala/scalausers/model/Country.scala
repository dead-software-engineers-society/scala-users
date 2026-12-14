package scalausers.model

import cats.Eq
import cats.derived.*
import io.circe.Codec
import refined4s.*
import refined4s.modules.cats.derivation.*
import refined4s.modules.circe.derivation.*
import refined4s.modules.circe.derivation.types.all.given
import refined4s.modules.extras.derivation.*
import refined4s.modules.extras.derivation.types.all.given
import refined4s.types.all.*

/** A point on the world map. For a country, it is where the marker of the country is. */
final case class GeoPoint(latitude: GeoPoint.Latitude, longitude: GeoPoint.Longitude) derives Eq

object GeoPoint {

  type Latitude = Latitude.Type
  object Latitude
      extends InlinedRefined[Double],
        CirceRefinedCodec[Double],
        CatsEqShow[Double],
        CatsOrder[Double],
        ExtrasRender[Double] {
    override def invalidReason(a: Double): String = expectedMessage("a latitude from -90 to 90")
    override def predicate(a: Double): Boolean    = a >= -90.0 && a <= 90.0

    override inline def inlinedExpectedValue = "a latitude from -90 to 90"

    override inline def inlinedPredicate(inline a: Double): Boolean = a >= -90.0 && a <= 90.0
  }

  type Longitude = Longitude.Type
  object Longitude
      extends InlinedRefined[Double],
        CirceRefinedCodec[Double],
        CatsEqShow[Double],
        CatsOrder[Double],
        ExtrasRender[Double] {
    override def invalidReason(a: Double): String = expectedMessage("a longitude from -180 to 180")
    override def predicate(a: Double): Boolean    = a >= -180.0 && a <= 180.0

    override inline def inlinedExpectedValue = "a longitude from -180 to 180"

    override inline def inlinedPredicate(inline a: Double): Boolean = a >= -180.0 && a <= 180.0
  }
}

final case class Country(code: Country.Code, name: Country.Name, continent: Continent, position: GeoPoint) derives Eq

object Country {

  /** An ISO 3166-1 alpha-2 country code in lower case, for example `au`.
    *
    * The type checks only the shape. `CountriesSpec` in the `gen` module checks each code of the data file
    * against the ISO list of the JDK.
    */
  type Code = Code.Type
  object Code extends Refined[String], CirceRefinedCodec[String], CatsEqShow[String], ExtrasRender[String] {

    override def invalidReason(a: String): String =
      expectedMessage("an ISO 3166-1 alpha-2 country code in lower case, for example `au`")

    override def predicate(a: String): Boolean =
      a.matches("[a-z]{2}")
  }

  type Name = Name.Type
  object Name
      extends Refined[NonBlankString],
        CirceRefinedCodec[NonBlankString],
        CatsEqShow[NonBlankString],
        ExtrasRender[NonBlankString] {
    override def invalidReason(a: NonBlankString): String = expectedMessage(Text.Expected)
    override def predicate(a: NonBlankString): Boolean    = Text.isTrimmed(a)
  }

  /** The data file has the latitude and the longitude as fields of the country, not as one `position` object. */
  given countryCodec: Codec[Country] =
    Codec.forProduct5("code", "name", "continent", "latitude", "longitude") {
      (
        code: Country.Code,
        name: Country.Name,
        continent: Continent,
        latitude: GeoPoint.Latitude,
        longitude: GeoPoint.Longitude,
      ) =>
        Country(code, name, continent, GeoPoint(latitude, longitude))
    }(country => (country.code, country.name, country.continent, country.position.latitude, country.position.longitude))
}
