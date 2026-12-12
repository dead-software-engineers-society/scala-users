package scalausers.model

import cats.Eq
import cats.derived.*

/** A point on the world map. For a country, it is where the marker of the country is. */
final case class GeoPoint(latitude: Latitude, longitude: Longitude) derives Eq

final case class Country(code: CountryCode, name: CountryName, continent: Continent, position: GeoPoint) derives Eq
