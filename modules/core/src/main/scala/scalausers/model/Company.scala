package scalausers.model

import cats.Eq

/** The public page that shows that the company uses Scala. */
final case class Evidence(url: HttpsUrl, kind: EvidenceType, date: EvidenceDate)

object Evidence {
  given evidenceEq: Eq[Evidence] = Eq.fromUniversalEquals
}

/** One company in one country. A company with Scala work in 2 countries has 2 values. */
final case class Company(
  name: CompanyName,
  country: CountryCode,
  city: City,
  use: ScalaUse,
  evidence: Evidence,
  status: Status,
)

object Company {
  given companyEq: Eq[Company] = Eq.fromUniversalEquals
}
