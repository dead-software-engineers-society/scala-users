package scalausers.model

import cats.Eq
import cats.derived.*
import io.circe.Codec

/** A point on the world map. For a country, it is where the marker of the country is. */
final case class GeoPoint(latitude: Latitude, longitude: Longitude) derives Eq

final case class Country(code: CountryCode, name: CountryName, continent: Continent, position: GeoPoint) derives Eq

object Country {

  /** The data file has the latitude and the longitude as fields of the country, not as one `position` object. */
  given countryCodec: Codec[Country] =
    Codec.forProduct5("code", "name", "continent", "latitude", "longitude") {
      (code: CountryCode, name: CountryName, continent: Continent, latitude: Latitude, longitude: Longitude) =>
        Country(code, name, continent, GeoPoint(latitude, longitude))
    }(country => (country.code, country.name, country.continent, country.position.latitude, country.position.longitude))
}
