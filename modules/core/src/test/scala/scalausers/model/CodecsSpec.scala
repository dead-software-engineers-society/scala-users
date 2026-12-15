package scalausers.model

import hedgehog.*
import hedgehog.runner.*
import cats.syntax.all.*
import hedgehog.core.SourcePos
import io.circe.parser.decode
import io.circe.syntax.*
import refined4s.types.all.*
import scalausers.Gens

object CodecsSpec extends Properties {

  override def tests: List[Test] = List(
    property("decode(encode(catalog)) gives the catalog back", roundTrip),
    example("a catalog decodes from JSON with the field names of the data file", decodeExample),
    example("the encoder writes the field names of the data file", encodeExample),
    example("a company with no slug, or with a slug that is not valid, does not decode", invalidSlug),
    example("a status that is not allowed does not decode", invalidStatus),
    example("a URL that does not use https does not decode", invalidUrl),
    example("a country code that is not 2 lower-case letters does not decode", invalidCountryCode),
    example("an evidence type that is not accepted does not decode", invalidEvidenceType),
    example("an unknown continent does not decode", invalidContinent),
    example("a date decodes from a string and from a number, and a wrong date does not decode", dates),
    example("the errors of the catalog rules are in the decoding error", catalogErrors),
    example("a location with only some of use, evidence and status does not decode", partialWork),
    example("a headquarters with no city does not decode", headquartersWithoutCity),
    example("an office with no city, a location with no Scala work and no offices decode", optionalFields),
    example("the encoder writes no city and no Scala work for a location that has none", encodeOptionalFields),
    example("a closed date and a team city decode, and the encoder writes them", closedAndTeamCity),
    example("a team city with no Scala work does not decode", teamCityWithoutWork),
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
       |      "slug": "scala-shop",
       |      "headquarters": {
       |        "country": "$companyCountry",
       |        "city": "Sydney",
       |        "use": "Payments backend with Cats Effect",
       |        "evidence": { "url": "$url", "type": "$kind", "date": $date },
       |        "status": "$status"
       |      },
       |      "offices": []
       |    }
       |  ]
       |}""".stripMargin

  private val validJson: String =
    json("au", "active", "https://example.com/blog/scala", "engineering-blog", "\"2024-05\"", "oceania", "-25.0", "au")

  private val expected: (List[Country], List[Company]) = (
    List(
      Country(
        Country.Code("au"),
        Country.Name(NonBlankString("Australia")),
        Continent.Oceania,
        GeoPoint(GeoPoint.Latitude(-25.0), GeoPoint.Longitude(134.0)),
      )
    ),
    List(
      Company(
        Company.Name(NonBlankString("Scala Shop")),
        Company.Slug("scala-shop"),
        Location.Headquarters(
          Country.Code("au"),
          Company.City(NonBlankString("Sydney")),
          ScalaWork(
            Company.ScalaUse(NonBlankString("Payments backend with Cats Effect")),
            Evidence(
              HttpsUrl.unsafeFrom(Uri("https://example.com/blog/scala")),
              EvidenceType.EngineeringBlog,
              EvidenceDate.OfYearMonth(EvidenceDate.Year(2024), EvidenceDate.Month(Month(5))),
            ),
            Status.Active,
            none[Company.City],
          ).some,
        ),
        Nil,
        none[EvidenceDate],
      )
    ),
  )

  private def failsWith(raw: String, part: String)(using SourcePos): Result =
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

  def invalidSlug: Result = {
    val slugLine = "\"slug\": \"scala-shop\","
    Result.all(
      List(
        Result.assert(validJson.contains(slugLine)).log("the valid JSON has the slug"),
        failsWith(validJson.replace(slugLine, ""), "slug"),
        failsWith(validJson.replace(slugLine, "\"slug\": \"Scala Shop\","), "slug"),
        failsWith(validJson.replace(slugLine, "\"slug\": \"scala--shop\","), "slug"),
      )
    )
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
        .map(_.companies.flatMap(_.work.map(_._2.evidence.date)))
        .left
        .map(_.getMessage)
    Result.all(
      List(
        decoded("\"2024-05\"", "active") ==== Right(
          List(EvidenceDate.OfYearMonth(EvidenceDate.Year(2024), EvidenceDate.Month(Month(5))))
        ),
        decoded("\"2016\"", "old-evidence") ==== Right(
          List(EvidenceDate.OfYear(EvidenceDate.Year(2016)))
        ),
        decoded("2016", "old-evidence") ==== Right(
          List(EvidenceDate.OfYear(EvidenceDate.Year(2016)))
        ),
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

  /** The data file with Australia and New Zealand, and the company `Scala Shop` with these 2 locations. */
  private def twoLocations(headquarters: String, office: String): String =
    s"""{
       |  "countries": [
       |    { "code": "au", "name": "Australia", "continent": "oceania", "latitude": -25.0, "longitude": 134.0 },
       |    { "code": "nz", "name": "New Zealand", "continent": "oceania", "latitude": -41.0, "longitude": 174.0 }
       |  ],
       |  "companies": [
       |    { "name": "Scala Shop", "slug": "scala-shop", "headquarters": $headquarters, "offices": [$office] }
       |  ]
       |}""".stripMargin

  private val work: String =
    """"use": "Payments backend", "evidence": { "url": "https://example.com/a", "type": "talk", "date": "2024-05" }, "status": "active""""

  def partialWork: Result =
    Result.all(
      List(
        """"use": "Payments backend"""",
        """"status": "active"""",
        """"use": "Payments backend", "evidence": { "url": "https://example.com/a", "type": "talk", "date": "2024-05" }""",
      ).flatMap { fields =>
        List(
          failsWith(
            twoLocations(s"""{ "country": "au", "city": "Sydney", $fields }""", s"""{ "country": "nz", $work }"""),
            "A location must have `use`, `evidence` and `status` together, or none of them.",
          ),
          failsWith(
            twoLocations(s"""{ "country": "au", "city": "Sydney", $work }""", s"""{ "country": "nz", $fields }"""),
            "A location must have `use`, `evidence` and `status` together, or none of them.",
          ),
        )
      }
    )

  def headquartersWithoutCity: Result =
    failsWith(twoLocations(s"""{ "country": "au", $work }""", """{ "country": "nz" }"""), "city")

  def optionalFields: Result = {
    val noOffices = s"""{
       |  "countries": [
       |    { "code": "au", "name": "Australia", "continent": "oceania", "latitude": -25.0, "longitude": 134.0 }
       |  ],
       |  "companies": [ { "name": "Scala Shop", "slug": "scala-shop", "headquarters": { "country": "au", "city": "Sydney", $work } } ]
       |}""".stripMargin
    Result.all(
      List(
        decode[Catalog](twoLocations(s"""{ "country": "au", "city": "Sydney" }""", s"""{ "country": "nz", $work }"""))
          .map(_.companies.map(company => (company.headquarters.work.isEmpty, company.offices.map(_.city)))) ==== Right(
          List((true, List(none[Company.City])))
        ),
        decode[Catalog](noOffices).map(_.companies.map(_.offices)) ==== Right(List(Nil)),
      )
    )
  }

  def encodeOptionalFields: Result =
    decode[Catalog](twoLocations(s"""{ "country": "au", "city": "Sydney", $work }""", """{ "country": "nz" }"""))
      .map(_.companies.map(_.asJson.noSpaces)) ==== Right(
      List(
        """{"name":"Scala Shop","slug":"scala-shop","headquarters":{"country":"au","city":"Sydney","use":"Payments backend",""" +
          """"evidence":{"url":"https://example.com/a","type":"talk","date":"2024-05"},"status":"active"},""" +
          """"offices":[{"country":"nz"}]}"""
      )
    )

  def closedAndTeamCity: Result = {
    val raw = s"""{
       |  "countries": [
       |    { "code": "au", "name": "Australia", "continent": "oceania", "latitude": -25.0, "longitude": 134.0 }
       |  ],
       |  "companies": [
       |    {
       |      "name": "Scala Shop",
       |      "slug": "scala-shop",
       |      "headquarters": { "country": "au", "city": "Sydney", $work, "team-city": "Melbourne" },
       |      "closed": "2023-09"
       |    }
       |  ]
       |}""".stripMargin
    decode[Catalog](raw).map(_.companies.map { company =>
      (
        company.closed,
        company.headquarters.work.flatMap(_.city).map(_.value.value),
        company.asJson.noSpaces.contains(""""team-city":"Melbourne""""),
        company.asJson.noSpaces.contains(""""closed":"2023-09""""),
      )
    }) ==== Right(
      List(
        (
          EvidenceDate.OfYearMonth(EvidenceDate.Year(2023), EvidenceDate.Month(Month(9))).some,
          "Melbourne".some,
          true,
          true,
        )
      )
    )
  }

  def teamCityWithoutWork: Result =
    failsWith(
      twoLocations(
        s"""{ "country": "au", "city": "Sydney", $work }""",
        """{ "country": "nz", "team-city": "Auckland" }"""
      ),
      "A location with `team-city` must have `use`, `evidence` and `status`.",
    )
}
