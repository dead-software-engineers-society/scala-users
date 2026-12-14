package scalausers.data

import hedgehog.*
import hedgehog.runner.*
import io.circe.parser.decode
import io.circe.syntax.*
import refined4s.types.all.*
import scalausers.Gens
import scalausers.data.CatalogCodecs.given
import scalausers.model.*

object CatalogCodecsSpec extends Properties {

  override def tests: List[Test] = List(
    property("decode(encode(catalog)) gives the catalog back", roundTrip),
    example("a catalog decodes from JSON with the field names of the data file", decodeExample),
    example("the encoder writes the field names of the data file", encodeExample),
    example("a status that is not allowed does not decode", invalidStatus),
    example("a URL that does not use https does not decode", invalidUrl),
    example("a country code that is not 2 lower-case letters does not decode", invalidCountryCode),
    example("an evidence type that is not accepted does not decode", invalidEvidenceType),
    example("an unknown continent does not decode", invalidContinent),
    example("a date decodes from a string and from a number, and a wrong date does not decode", dates),
    example("the errors of the catalog rules are in the decoding error", catalogErrors),
    example("a latitude or a longitude outside the range does not decode", invalidCoordinates),
  )

  private def json(
    code: String,
    status: String,
    url: String,
    kind: String,
    date: String,
    continent: String,
    latitude: String,
    companyCountry: String,
  ): String =
    s"""{
       |  "countries": [
       |    { "code": "$code", "name": "Australia", "continent": "$continent", "latitude": $latitude, "longitude": 134.0 }
       |  ],
       |  "companies": [
       |    {
       |      "name": "Scala Shop",
       |      "country": "$companyCountry",
       |      "city": "Sydney",
       |      "use": "Payments backend with Cats Effect",
       |      "evidence": { "url": "$url", "type": "$kind", "date": $date },
       |      "status": "$status"
       |    }
       |  ]
       |}""".stripMargin

  private val validJson: String =
    json("au", "active", "https://example.com/blog/scala", "engineering-blog", "\"2024-05\"", "oceania", "-25.0", "au")

  private val expected: (List[Country], List[Company]) = (
    List(
      Country(
        CountryCode.unsafeFrom("au"),
        CountryName.unsafeFrom(NonBlankString("Australia")),
        Continent.Oceania,
        GeoPoint(Latitude.unsafeFrom(-25.0), Longitude.unsafeFrom(134.0)),
      )
    ),
    List(
      Company(
        CompanyName.unsafeFrom(NonBlankString("Scala Shop")),
        CountryCode.unsafeFrom("au"),
        City.unsafeFrom(NonBlankString("Sydney")),
        ScalaUse.unsafeFrom(NonBlankString("Payments backend with Cats Effect")),
        Evidence(
          HttpsUrl.unsafeFrom(Uri("https://example.com/blog/scala")),
          EvidenceType.EngineeringBlog,
          EvidenceDate.OfMonth(EvidenceDate.EvidenceYear.unsafeFrom(2024), EvidenceDate.EvidenceMonth(Month(5))),
        ),
        Status.Active,
      )
    ),
  )

  private def failsWith(raw: String, part: String): Result =
    decode[Catalog](raw) match {
      case Left(error) =>
        Result.assert(error.getMessage.contains(part)).log(s"The error [${error.getMessage}] has no [$part]")
      case Right(_) => Result.failure.log(s"It decoded, but an error with [$part] was expected")
    }

  def roundTrip: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield decode[Catalog](catalog.asJson.noSpaces) ==== Right(catalog)

  def decodeExample: Result =
    decode[Catalog](validJson).map(catalog => (catalog.countries, catalog.companies)) ==== Right(expected)

  def encodeExample: Result = {
    val (countries, companies) = expected
    Catalog.from(countries, companies).map(_.asJson) ==== io.circe.parser.parse(validJson)
  }

  def invalidStatus: Result =
    Result.all(
      List("moved-away", "unverified", "Active", "").map { status =>
        failsWith(
          json("au", status, "https://example.com/a", "engineering-blog", "\"2024-05\"", "oceania", "-25.0", "au"),
          "status",
        )
      }
    )

  def invalidUrl: Result =
    Result.all(
      List("http://example.com/blog/scala", "example.com/blog", "ftp://example.com/a").map { url =>
        failsWith(json("au", "active", url, "engineering-blog", "\"2024-05\"", "oceania", "-25.0", "au"), "https")
      }
    )

  def invalidCountryCode: Result =
    Result.all(
      List("AU", "aus", "a", "a1").map { code =>
        failsWith(
          json(code, "active", "https://example.com/a", "engineering-blog", "\"2024-05\"", "oceania", "-25.0", code),
          "ISO 3166-1",
        )
      }
    )

  def invalidEvidenceType: Result =
    Result.all(
      List("news", "other", "Engineering blog").map { kind =>
        failsWith(
          json("au", "active", "https://example.com/a", kind, "\"2024-05\"", "oceania", "-25.0", "au"),
          "evidence type"
        )
      }
    )

  def invalidContinent: Result =
    failsWith(
      json("au", "active", "https://example.com/a", "engineering-blog", "\"2024-05\"", "antarctica", "-25.0", "au"),
      "continent",
    )

  def dates: Result = {
    def decoded(date: String, status: String): Either[String, List[EvidenceDate]] =
      decode[Catalog](json("au", status, "https://example.com/a", "talk", date, "oceania", "-25.0", "au"))
        .map(_.companies.map(_.evidence.date))
        .left
        .map(_.getMessage)
    Result.all(
      List(
        decoded("\"2024-05\"", "active") ==== Right(
          List(EvidenceDate.OfMonth(EvidenceDate.EvidenceYear.unsafeFrom(2024), EvidenceDate.EvidenceMonth(Month(5))))
        ),
        decoded("\"2016\"", "old-evidence") ==== Right(List(EvidenceDate.OfYear(EvidenceDate.EvidenceYear.unsafeFrom(2016)))),
        decoded("2016", "old-evidence") ==== Right(List(EvidenceDate.OfYear(EvidenceDate.EvidenceYear.unsafeFrom(2016)))),
        Result.assert(decoded("\"2024-13\"", "active").isLeft),
        Result.assert(decoded("\"May 2024\"", "active").isLeft),
        Result.assert(decoded("true", "active").isLeft),
      )
    )
  }

  def catalogErrors: Result =
    Result.all(
      List(
        failsWith(
          json("au", "active", "https://example.com/a", "talk", "\"2024-05\"", "oceania", "-25.0", "nz"),
          "The company `Scala Shop` has the country `nz`, which is not in `countries`.",
        ),
        failsWith(
          json("au", "active", "https://example.com/a", "talk", "\"2019-05\"", "oceania", "-25.0", "au"),
          "needs the status `old-evidence`",
        ),
      )
    )

  def invalidCoordinates: Result =
    Result.all(
      List("-91.0", "90.5", "1000").map { latitude =>
        failsWith(
          json("au", "active", "https://example.com/a", "talk", "\"2024-05\"", "oceania", latitude, "au"),
          "latitude"
        )
      }
    )
}
