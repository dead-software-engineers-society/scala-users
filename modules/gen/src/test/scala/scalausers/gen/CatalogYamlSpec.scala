package scalausers.gen

import refined4s.types.all.*
import hedgehog.*
import hedgehog.runner.*
import io.circe.syntax.*
import scalausers.Gens
import scalausers.data.CatalogCodecs.given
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
    example("the same company two times in one country gives an error", duplicate),
  )

  private def yaml(code: String, status: String, url: String, date: String): String =
    s"""# A comment
       |countries:
       |  - code: $code
       |    name: "Norway"
       |    continent: europe
       |    latitude: 61.0
       |    longitude: 9.0
       |
       |companies:
       |  # Norway
       |  - name: "Cognite"
       |    country: $code
       |    city: "Oslo"
       |    use: "Industrial data platform and its Scala SDK"
       |    evidence:
       |      url: "$url"
       |      type: open-source
       |      date: $date
       |    status: $status
       |""".stripMargin

  private val url = "https://github.com/cognitedata/cognite-sdk-scala"

  private def failsWith(raw: String, part: String): Result =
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
              CountryCode.unsafeFrom("no"),
              CountryName.unsafeFrom(NonBlankString("Norway")),
              Continent.Europe,
              GeoPoint(Latitude.unsafeFrom(61.0), Longitude.unsafeFrom(9.0)),
            )
          ),
          List(
            Company(
              CompanyName.unsafeFrom(NonBlankString("Cognite")),
              CountryCode.unsafeFrom("no"),
              City.unsafeFrom(NonBlankString("Oslo")),
              ScalaUse.unsafeFrom(NonBlankString("Industrial data platform and its Scala SDK")),
              Evidence(
                HttpsUrl.unsafeFrom(Uri.unsafeFrom(url)),
                EvidenceType.OpenSource,
                EvidenceDate.OfMonth(EvidenceDate.EvidenceYear.unsafeFrom(2026), EvidenceDate.EvidenceMonth(Month(12)))
              ),
              Status.Active,
            )
          ),
        )
      )

  def norway: Result =
    Result.all(
      List("\"no\"", "no").map { code =>
        CatalogYaml
          .decode(yaml(code, "active", url, "\"2026-12\""))
          .map(_.companies.map(_.country.value)) ==== Right(
          List("no")
        )
      }
    )

  def yearAsNumber: Result =
    CatalogYaml.decode(yaml("\"no\"", "old-evidence", url, "2016")).map(_.companies.map(_.evidence.date)) ====
      Right(List(EvidenceDate.OfYear(EvidenceDate.EvidenceYear.unsafeFrom(2016))))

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
    failsWith(one + entry, "The company `Cognite` is in the country `no` more than one time.")
  }
}
