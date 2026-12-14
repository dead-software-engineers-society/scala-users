package scalausers.model

import cats.Eq
import cats.derived.*
import io.circe.Codec
import refined4s.*
import refined4s.modules.cats.derivation.*
import refined4s.modules.circe.derivation.*
import refined4s.modules.circe.derivation.types.all.given
import refined4s.modules.extras.derivation.*
import refined4s.modules.extras.derivation.types.all.given
import refined4s.types.all.*

/** The public page that shows that the company uses Scala. */
final case class Evidence(url: HttpsUrl, kind: EvidenceType, date: EvidenceDate) derives Eq

object Evidence {

  given evidenceCodec: Codec[Evidence] =
    Codec.forProduct3("url", "type", "date")(Evidence.apply)(evidence => (evidence.url, evidence.kind, evidence.date))
}

/** One company in one country. A company with Scala work in 2 countries has 2 values. */
final case class Company(
  name: Company.Name,
  country: Country.Code,
  city: Company.City,
  use: Company.ScalaUse,
  evidence: Evidence,
  status: Status,
) derives Eq

object Company {

  type Name = Name.Type
  object Name
      extends InlinedRefined[NonBlankString],
        CirceRefinedCodec[NonBlankString],
        CatsEqShow[NonBlankString],
        ExtrasRender[NonBlankString] {
    override def invalidReason(a: NonBlankString): String = expectedMessage(Text.Expected)
    override def predicate(a: NonBlankString): Boolean    = CompanyMacros.isValidText(a.value)

    override inline def inlinedExpectedValue = Text.Expected

    override inline def inlinedPredicate(inline a: NonBlankString): Boolean =
      ${ CompanyMacros.isValidNameLiteral('a) }
  }

  type City = City.Type
  object City
      extends InlinedRefined[NonBlankString],
        CirceRefinedCodec[NonBlankString],
        CatsEqShow[NonBlankString],
        ExtrasRender[NonBlankString] {
    override def invalidReason(a: NonBlankString): String = expectedMessage(Text.Expected)
    override def predicate(a: NonBlankString): Boolean    = CompanyMacros.isValidText(a.value)

    override inline def inlinedExpectedValue = Text.Expected

    override inline def inlinedPredicate(inline a: NonBlankString): Boolean =
      ${ CompanyMacros.isValidCityLiteral('a) }
  }

  /** What the company uses Scala for, as one short text. */
  type ScalaUse = ScalaUse.Type
  object ScalaUse
      extends InlinedRefined[NonBlankString],
        CirceRefinedCodec[NonBlankString],
        CatsEqShow[NonBlankString],
        ExtrasRender[NonBlankString] {
    override def invalidReason(a: NonBlankString): String = expectedMessage(Text.Expected)
    override def predicate(a: NonBlankString): Boolean    = CompanyMacros.isValidText(a.value)

    override inline def inlinedExpectedValue = Text.Expected

    override inline def inlinedPredicate(inline a: NonBlankString): Boolean =
      ${ CompanyMacros.isValidScalaUseLiteral('a) }
  }

  given companyCodec: Codec[Company] =
    Codec.forProduct6("name", "country", "city", "use", "evidence", "status")(Company.apply)(company =>
      (company.name, company.country, company.city, company.use, company.evidence, company.status)
    )
}
