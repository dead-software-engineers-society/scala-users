package scalausers.model

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import io.circe.{Codec, Decoder, DecodingFailure, Encoder, Json}
import io.circe.syntax.*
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

/** The Scala work of a company in one of its locations: what it uses Scala for, the public page that shows it, how
  * new that page is, and the city where the Scala team works when it is not the city of the location.
  */
final case class ScalaWork(use: Company.ScalaUse, evidence: Evidence, status: Status, city: Option[Company.City])
    derives Eq

/** A country where a company has its headquarters or an office. Each location can have its own Scala work. */
enum Location derives Eq {

  /** The main office of the company. The city is necessary. */
  case Headquarters(country: Country.Code, city: Company.City, work: Option[ScalaWork])

  /** Another office of the company. The city is optional. */
  case Office(country: Country.Code, city: Option[Company.City], work: Option[ScalaWork])
}

object Location {

  extension (location: Location) {

    def country: Country.Code = location match {
      case Location.Headquarters(country, _, _) => country
      case Location.Office(country, _, _) => country
    }

    def city: Option[Company.City] = location match {
      case Location.Headquarters(_, city, _) => city.some
      case Location.Office(_, city, _) => city
    }

    def work: Option[ScalaWork] = location match {
      case Location.Headquarters(_, _, work) => work
      case Location.Office(_, _, work) => work
    }

    def isHeadquarters: Boolean = location match {
      case Location.Headquarters(_, _, _) => true
      case Location.Office(_, _, _) => false
    }
  }

  private val WorkFields: String = "A location must have `use`, `evidence` and `status` together, or none of them."
  private val TeamCity: String   = "A location with `team-city` must have `use`, `evidence` and `status`."

  /** The data file has the Scala work as optional fields of the location, not as one `work` object: `use`,
    * `evidence` and `status` together, and `team-city` only with them.
    */
  private val workDecoder: Decoder[Option[ScalaWork]] =
    Decoder.instance { cursor =>
      (
        cursor.get[Option[Company.ScalaUse]]("use"),
        cursor.get[Option[Evidence]]("evidence"),
        cursor.get[Option[Status]]("status"),
        cursor.get[Option[Company.City]]("team-city"),
      ).tupled
        .flatMap {
          case (Some(use), Some(evidence), Some(status), city) => ScalaWork(use, evidence, status, city).some.asRight
          case (None, None, None, None) => none[ScalaWork].asRight
          case (None, None, None, Some(_)) => DecodingFailure(TeamCity, cursor.history).asLeft
          case _ => DecodingFailure(WorkFields, cursor.history).asLeft
        }
    }

  private def workFields(work: Option[ScalaWork]): List[(String, Json)] =
    work
      .toList
      .flatMap(work =>
        List("use" -> work.use.asJson, "evidence" -> work.evidence.asJson, "status" -> work.status.asJson) ++
          work.city.toList.map(city => "team-city" -> city.asJson)
      )

  given headquartersCodec: Codec[Location.Headquarters] =
    Codec.from(
      Decoder.instance(cursor =>
        (cursor.get[Country.Code]("country"), cursor.get[Company.City]("city"), workDecoder(cursor))
          .mapN(Location.Headquarters.apply)
      ),
      Encoder.instance(headquarters =>
        Json.fromFields(
          List("country" -> headquarters.country.asJson, "city" -> headquarters.city.asJson) ++
            workFields(headquarters.work)
        )
      ),
    )

  given officeCodec: Codec[Location.Office] =
    Codec.from(
      Decoder.instance(cursor =>
        (cursor.get[Country.Code]("country"), cursor.get[Option[Company.City]]("city"), workDecoder(cursor))
          .mapN(Location.Office.apply)
      ),
      Encoder.instance(office =>
        Json.fromFields(
          ("country" -> office.country.asJson) :: office.city.toList.map(city => "city" -> city.asJson) ++
            workFields(office.work)
        )
      ),
    )
}

/** A company with its headquarters and its other offices. The data file has each company one time. `slug` is the last
  * part of the address of the company page, for example `#/company/x-twitter`. `closed` is the year or the month when
  * the company stopped to exist, if it did.
  */
final case class Company(
  name: Company.Name,
  slug: Company.Slug,
  headquarters: Location.Headquarters,
  offices: List[Location.Office],
  closed: Option[EvidenceDate],
) derives Eq

/** A company in one of its locations: one card of the site. */
final case class CompanyLocation(company: Company, location: Location) derives Eq

object CompanyLocation {

  extension (entry: CompanyLocation) {

    /** The Scala work that the card shows, with the country where it is: the work of this location, or else the
      * first work of the company (see [[Company.work]]).
      */
    def work: Option[(Country.Code, ScalaWork)] =
      entry.location.work.map(work => entry.location.country -> work).orElse(entry.company.work)

    /** The status that the card shows: [[Status.Closed]] for a closed company, else the status of its work. */
    def status: Option[Status] =
      entry.company.closed.as(Status.Closed).orElse(entry.work.map(_._2.status))
  }
}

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

  /** The last part of the address of a company page: groups of lower-case letters and digits, with one `-` between 2
    * groups, for example `x-twitter`. It is in the data file, so that the address stays the same when the name changes.
    */
  type Slug = Slug.Type
  object Slug extends InlinedRefined[String], CirceRefinedCodec[String], CatsEqShow[String], ExtrasRender[String] {

    override def invalidReason(a: String): String =
      expectedMessage("lower-case letters and digits, with one `-` between 2 groups, for example `x-twitter`")

    override def predicate(a: String): Boolean = CompanyMacros.isValidSlug(a)

    override inline def inlinedExpectedValue =
      "lower-case letters and digits, with one `-` between 2 groups, for example `x-twitter`"

    override inline def inlinedPredicate(inline a: String): Boolean =
      ${ CompanyMacros.isValidSlugLiteral('a) }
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

  extension (company: Company) {

    /** The headquarters first, then the offices in the order of the data file. */
    def locations: List[Location] = company.headquarters :: company.offices

    /** The first Scala work of the company, with its country: the work of the headquarters, or else of the first
      * office that has one. Each company of a catalog has one (see [[CatalogError.NoScalaWork]]).
      */
    def work: Option[(Country.Code, ScalaWork)] =
      company.locations.collectFirstSome(location => location.work.map(work => location.country -> work))
  }

  /** The data file can leave out `offices` for a company with no office outside its headquarters country, and
    * `closed` for a company that exists.
    */
  given companyCodec: Codec[Company] =
    Codec.from(
      Decoder.instance(cursor =>
        (
          cursor.get[Company.Name]("name"),
          cursor.get[Company.Slug]("slug"),
          cursor.get[Location.Headquarters]("headquarters"),
          cursor.getOrElse[List[Location.Office]]("offices")(Nil),
          cursor.get[Option[EvidenceDate]]("closed"),
        ).mapN(Company.apply)
      ),
      Encoder.instance(company =>
        Json.fromFields(
          List(
            "name"         -> company.name.asJson,
            "slug"         -> company.slug.asJson,
            "headquarters" -> company.headquarters.asJson,
            "offices"      -> company.offices.asJson,
          ) ++ company.closed.toList.map(date => "closed" -> date.asJson)
        )
      ),
    )
}
