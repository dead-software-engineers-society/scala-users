package scalausers.model

import cats.Eq

/** A point on the world map. For a country, it is where the marker of the country is. */
final case class GeoPoint(latitude: Latitude, longitude: Longitude)

object GeoPoint {
  given geoPointEq: Eq[GeoPoint] = Eq.fromUniversalEquals
}

final case class Country(code: CountryCode, name: CountryName, continent: Continent, position: GeoPoint)

object Country {
  given countryEq: Eq[Country] = Eq.fromUniversalEquals
}
