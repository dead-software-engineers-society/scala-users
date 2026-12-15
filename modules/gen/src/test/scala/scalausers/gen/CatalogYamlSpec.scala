package scalausers.gen

import hedgehog.*
import hedgehog.core.SourcePos
import hedgehog.runner.*
import io.circe.syntax.*
import refined4s.types.all.*
import scalausers.Gens
import scalausers.model.*

object CatalogYamlSpec extends Properties {

  override def tests: List[Test] = List(
    example("a catalog decodes from YAML", decodeExample),
    example("the country code of Norway is a text with and without quotation marks", norway),
    example("a year with no quotation marks decodes", yearAsNumber),
    property("a catalog that is written as JSON decodes as YAML, because JSON is YAML", jsonIsYaml),
    example("YAML that is not valid gives an error", notYaml),
    example("a status that is not allowed gives an error that names the value", invalidStatus),
    example("a URL with http gives an error", httpUrl),
    example("the same company two times gives an error", duplicate),
    example("an office with a city and its own Scala work decodes", officeWithWork),
    example("a closed date and a team city decode", closedAndTeamCity),
  )

  private def yaml(code: String, status: String, url: String, date: String): String =
    s"""# A comment
       |countries:
       |  - code: $code
       |    name: "Norway"
       |    continent: europe
       |    latitude: 61.0
       |    longitude: 9.0
       |  - code: "se"
       |    name: "Sweden"
       |    continent: europe
       |    latitude: 62.0
       |    longitude: 15.0
       |
       |companies:
       |  - name: "Cognite"
       |    slug: "cognite"
       |    headquarters:
       |      country: $code
       |      city: "Oslo"
       |      use: "Industrial data platform and its Scala SDK"
       |      evidence:
       |        url: "$url"
       |        type: open-source
       |        date: $date
       |      status: $status
       |    offices:
       |      - country: "se"
       |""".stripMargin

  private val url = "https://github.com/cognitedata/cognite-sdk-scala"

  private def failsWith(raw: String, part: String)(using SourcePos): Result =
    CatalogYaml.decode(raw) match {
      case Left(error) =>
        val message = GenError.message(error)
        Result.assert(message.contains(part)).log(s"The error [$message] has no [$part]")
      case Right(_) => Result.failure.log(s"It decoded, but an error with [$part] was expected")
    }

  def decodeExample: Result =
    CatalogYaml
      .decode(yaml("\"no\"", "active", url, "\"2026-12\""))
      .map(catalog => (catalog.countries, catalog.companies)) ====
      Right(
        (
          List(
            Country(
              Country.Code("no"),
              Country.Name(NonBlankString("Norway")),
              Continent.Europe,
              GeoPoint(GeoPoint.Latitude(61.0), GeoPoint.Longitude(9.0)),
            ),
            Country(
              Country.Code("se"),
              Country.Name(NonBlankString("Sweden")),
              Continent.Europe,
              GeoPoint(GeoPoint.Latitude(62.0), GeoPoint.Longitude(15.0)),
            ),
          ),
          List(
            Company(
              Company.Name(NonBlankString("Cognite")),
              Company.Slug("cognite"),
              Location.Headquarters(
                Country.Code("no"),
                Company.City(NonBlankString("Oslo")),
                Some(
                  ScalaWork(
                    Company.ScalaUse(NonBlankString("Industrial data platform and its Scala SDK")),
                    Evidence(
                      HttpsUrl.unsafeFrom(Uri.unsafeFrom(url)),
                      EvidenceType.OpenSource,
                      EvidenceDate.OfYearMonth(EvidenceDate.Year(2026), EvidenceDate.Month(Month(12)))
                    ),
                    Status.Active,
                    None,
                  )
                ),
              ),
              List(Location.Office(Country.Code("se"), None, None)),
              None,
            )
          ),
        )
      )

  def norway: Result =
    Result.all(
      List("\"no\"", "no").map { code =>
        CatalogYaml
          .decode(yaml(code, "active", url, "\"2026-12\""))
          .map(_.companies.map(_.headquarters.country.value)) ==== Right(
          List("no")
        )
      }
    )

  def yearAsNumber: Result =
    CatalogYaml
      .decode(yaml("\"no\"", "old-evidence", url, "2016"))
      .map(_.companies.flatMap(_.work.map(_._2.evidence.date))) ====
      Right(List(EvidenceDate.OfYear(EvidenceDate.Year(2016))))

  def jsonIsYaml: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield CatalogYaml.decode(catalog.asJson.spaces2) ==== Right(catalog)

  def notYaml: Result =
    Result.all(
      List(
        failsWith("countries: [unclosed", "YAML"),
        failsWith("just a text", "countries"),
        failsWith("", "not valid YAML"),
        failsWith("# only a comment", "not valid YAML"),
      )
    )

  def invalidStatus: Result =
    Result.all(
      List("moved-away", "unverified").map(status =>
        failsWith(yaml("\"no\"", status, url, "\"2026-12\""), s"Unknown status: [$status]")
      )
    )

  def httpUrl: Result =
    failsWith(yaml("\"no\"", "active", "http://github.com/cognitedata/cognite-sdk-scala", "\"2026-12\""), "https://")

  def duplicate: Result = {
    val one   = yaml("\"no\"", "active", url, "\"2026-12\"")
    val entry = one.substring(one.indexOf("  - name:"))
    failsWith(one + entry, "The company `Cognite` is in `companies` more than one time.")
  }

  def officeWithWork: Result = {
    val office =
      s"""      - country: "se"
         |        city: "Stockholm"
         |        use: "Data pipelines"
         |        evidence:
         |          url: "https://example.com/jobs/1"
         |          type: job-ad
         |          date: "2025-03"
         |        status: active
         |""".stripMargin
    val raw    = yaml("\"no\"", "active", url, "\"2026-12\"").replace("      - country: \"se\"\n", office)
    CatalogYaml
      .decode(raw)
      .map(_.companies.flatMap(_.offices).map(o => (o.city.map(_.value.value), o.work.map(_.use.value.value)))) ====
      Right(List((Some("Stockholm"), Some("Data pipelines"))))
  }

  def closedAndTeamCity: Result = {
    val raw = yaml("\"no\"", "active", url, "\"2026-12\"")
      .replace("      status: active\n", "      status: active\n      team-city: \"Trondheim\"\n")
      .replace("    offices:\n", "    closed: \"2026\"\n    offices:\n")
    CatalogYaml
      .decode(raw)
      .map(_.companies.map(c => (c.closed, c.headquarters.work.flatMap(_.city).map(_.value.value)))) ====
      Right(List((Some(EvidenceDate.OfYear(EvidenceDate.Year(2026))), Some("Trondheim"))))
  }
}
