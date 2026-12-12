package scalausers.data

import cats.syntax.all.*
import io.circe.{Codec, Decoder, Encoder}
import scalausers.model.*

/** The circe codecs of the data. The JSON has the same field names as the YAML data file.
  *
  * The refined types (`CountryCode`, `HttpsUrl` and the others) get their codecs from their companions.
  */
object CatalogCodecs {

  private def slugCodec[A](what: String, all: List[A])(slug: A => String, fromSlug: String => Option[A]): Codec[A] =
    Codec.from(
      Decoder[String].emap { raw =>
        fromSlug(raw).toRight(s"Unknown $what: [$raw]. The allowed values are: ${all.map(slug).mkString(", ")}.")
      },
      Encoder[String].contramap(slug),
    )

  given statusCodec: Codec[Status] = slugCodec("status", Status.all)(Status.slug, Status.fromSlug)

  given evidenceTypeCodec: Codec[EvidenceType] =
    slugCodec("evidence type", EvidenceType.all)(EvidenceType.slug, EvidenceType.fromSlug)

  given continentCodec: Codec[Continent] = slugCodec("continent", Continent.all)(Continent.slug, Continent.fromSlug)

  /** A year with no quotation marks in YAML is a number, so the decoder takes a string or a whole number. */
  given evidenceDateDecoder: Decoder[EvidenceDate] =
    Decoder[String].or(Decoder[Int].map(_.toString)).emap(EvidenceDate.from)

  given evidenceDateEncoder: Encoder[EvidenceDate] = Encoder[String].contramap(EvidenceDate.render)

  given evidenceCodec: Codec[Evidence] =
    Codec.forProduct3("url", "type", "date")(Evidence.apply)(evidence => (evidence.url, evidence.kind, evidence.date))

  given companyCodec: Codec[Company] =
    Codec.forProduct6("name", "country", "city", "use", "evidence", "status")(Company.apply)(company =>
      (company.name, company.country, company.city, company.use, company.evidence, company.status)
    )

  given countryDecoder: Decoder[Country] =
    Decoder.forProduct5("code", "name", "continent", "latitude", "longitude") {
      (code: CountryCode, name: CountryName, continent: Continent, latitude: Latitude, longitude: Longitude) =>
        Country(code, name, continent, GeoPoint(latitude, longitude))
    }

  given countryEncoder: Encoder[Country] =
    Encoder.forProduct5("code", "name", "continent", "latitude", "longitude")(country =>
      (country.code, country.name, country.continent, country.position.latitude, country.position.longitude)
    )

  /** Decodes the 2 lists and then checks the rules of [[Catalog.from]]. The error has the message of each broken rule. */
  given catalogDecoder: Decoder[Catalog] =
    Decoder
      .forProduct2("countries", "companies")((countries: List[Country], companies: List[Company]) =>
        (countries, companies)
      )
      .emap {
        case (countries, companies) =>
          Catalog.from(countries, companies).leftMap(_.map(CatalogError.message).toList.mkString(" "))
      }

  given catalogEncoder: Encoder[Catalog] =
    Encoder.forProduct2("countries", "companies")(catalog => (catalog.countries, catalog.companies))
}
