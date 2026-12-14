package scalausers.model

import cats.Eq
import cats.derived.*
import io.circe.Codec

/** The public page that shows that the company uses Scala. */
final case class Evidence(url: HttpsUrl, kind: EvidenceType, date: EvidenceDate) derives Eq

object Evidence {

  given evidenceCodec: Codec[Evidence] =
    Codec.forProduct3("url", "type", "date")(Evidence.apply)(evidence => (evidence.url, evidence.kind, evidence.date))
}

/** One company in one country. A company with Scala work in 2 countries has 2 values. */
final case class Company(
  name: CompanyName,
  country: CountryCode,
  city: City,
  use: ScalaUse,
  evidence: Evidence,
  status: Status,
) derives Eq

object Company {

  given companyCodec: Codec[Company] =
    Codec.forProduct6("name", "country", "city", "use", "evidence", "status")(Company.apply)(company =>
      (company.name, company.country, company.city, company.use, company.evidence, company.status)
    )
}
