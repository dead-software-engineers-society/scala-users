package scalausers.model

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import io.circe.Codec
import scalausers.data.CatalogCodecs

enum Continent derives Eq {
  case Europe
  case Asia
  case NorthAmerica
  case SouthAmerica
  case Oceania
  case Africa
}

object Continent {

  val all: List[Continent] =
    List(
      Continent.Europe,
      Continent.Asia,
      Continent.NorthAmerica,
      Continent.SouthAmerica,
      Continent.Oceania,
      Continent.Africa
    )

  given continentCodec: Codec[Continent] =
    CatalogCodecs.slugCodec("continent", Continent.all)(Continent.slug, Continent.fromSlug)

  def name(continent: Continent): String = continent match {
    case Continent.Europe => "Europe"
    case Continent.Asia => "Asia"
    case Continent.NorthAmerica => "North America"
    case Continent.SouthAmerica => "South America"
    case Continent.Oceania => "Oceania"
    case Continent.Africa => "Africa"
  }

  /** The value in the data file and in the address of the page, for example `north-america`. */
  def slug(continent: Continent): String = name(continent).toLowerCase.replace(' ', '-')

  def fromSlug(slug: String): Option[Continent] = all.find(continent => Continent.slug(continent) === slug)
}
