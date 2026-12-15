package scalausers.directory

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.all.*
import scalausers.Gens
import scalausers.model.*

object SearchSpec extends Properties {

  override def tests: List[Test] = List(
    example("fold makes lower case, removes accents and makes each run of spaces one space", foldExamples),
    property("fold of a folded text does not change it", foldIdempotent),
    property("the empty query matches each company", emptyQuery),
    property("a part of the name, the city, the use or the country finds the company, in any letter case", textFinds),
    example("the text matches without accents, and each word of the text must match", textExamples),
    property("the status filter keeps only companies whose card shows that status", statusFilter),
    example("a closed company has the status closed, and not the status of its work", closedStatus),
    property("the evidence filter keeps only companies with that kind of evidence", evidenceFilter),
    example("isEmpty is true only for a query with no text and no filter", isEmpty),
    example("hasText is true only when the search text has a word", hasText),
  )

  private val poland: Country = Country(
    Country.Code("pl"),
    Country.Name(NonBlankString("Poland")),
    Continent.Europe,
    GeoPoint(GeoPoint.Latitude(52.0), GeoPoint.Longitude(19.5)),
  )

  private val germany: Country = Country(
    Country.Code("de"),
    Country.Name(NonBlankString("Germany")),
    Continent.Europe,
    GeoPoint(GeoPoint.Latitude(51.0), GeoPoint.Longitude(10.0)),
  )

  private val virtusLab: Company = Company(
    Company.Name(NonBlankString("VirtusLab")),
    Company.Slug("virtuslab"),
    Location.Headquarters(
      poland.code,
      Company.City(NonBlankString("Kraków")),
      ScalaWork(
        Company.ScalaUse(NonBlankString("Scala tooling, including Scala CLI")),
        Evidence(
          HttpsUrl.unsafeFrom(Uri("https://github.com/VirtusLab/scala-cli")),
          EvidenceType.OpenSource,
          EvidenceDate.OfYearMonth(EvidenceDate.Year(2026), EvidenceDate.Month(Month(12)))
        ),
        Status.Active,
        none[Company.City],
      ).some,
    ),
    List(Location.Office(germany.code, none[Company.City], none[ScalaWork])),
    none[EvidenceDate],
  )

  private val company: CompanyLocation = CompanyLocation(virtusLab, virtusLab.headquarters)

  private val office: CompanyLocation =
    CompanyLocation(virtusLab, virtusLab.offices.headOption.getOrElse(virtusLab.headquarters))

  /** The company in its headquarters in the country `code`. */
  private def genEntry(name: String, code: Country.Code): Gen[CompanyLocation] =
    Gens.genCompany(name, code, Nil).map(company => CompanyLocation(company, company.headquarters))

  private def workOf(entry: CompanyLocation): Option[ScalaWork] = entry.work.map(_._2)

  private def text(value: String): Query = Query(value, none[Status], none[EvidenceType])

  def foldExamples: Result =
    Result.all(
      List(
        Search.fold("Kraków") ==== "krakow",
        Search.fold("  São   Paulo ") ==== "sao paulo",
        Search.fold("Cádiz") ==== "cadiz",
        Search.fold("Gdańsk") ==== "gdansk",
        Search.fold("Zürich") ==== "zurich",
        Search.fold("ING Bank") ==== "ing bank",
        Search.fold("") ==== "",
      )
    )

  def foldIdempotent: Property =
    for {
      value <- Gen.string(Gen.unicode, Range.linear(0, 30)).log("value")
    } yield Search.fold(Search.fold(value)) ==== Search.fold(value)

  def emptyQuery: Property =
    for {
      code    <- Gens.genCountryCode.log("code")
      country <- Gens.genCountry(code).log("country")
      company <- genEntry("Any Company", code).log("company")
    } yield Result.assert(Query.matches(Query.empty, company, country))

  def textFinds: Property =
    for {
      code    <- Gens.genCountryCode.log("code")
      country <- Gens.genCountry(code).log("country")
      company <- genEntry("Some Company 7", code).log("company")
      source  <-
        Gen
          .elementUnsafe(
            List(company.company.name.value.value, country.name.value.value) ++
              company.location.city.map(_.value.value).toList ++
              workOf(company).map(_.use.value.value).toList
          )
          .log("source")
      from    <- Gen.int(Range.linear(0, source.length - 1)).log("from")
      upper   <- Gen.boolean.log("upper")
    } yield {
      val part = source.drop(from)
      Result.assert(Query.matches(text(if (upper) part.toUpperCase else part.toLowerCase), company, country))
    }

  def textExamples: Result =
    Result.all(
      List(
        Query.matches(text("krakow"), company, poland) ==== true,
        Query.matches(text("KRAKÓW"), company, poland) ==== true,
        Query.matches(text("virtus poland"), company, poland) ==== true,
        Query.matches(text("  scala   cli "), company, poland) ==== true,
        Query.matches(text("open source"), company, poland) ==== true,
        Query.matches(text("virtus germany"), company, poland) ==== false,
        Query.matches(text("zio"), company, poland) ==== false,
        // The office in Germany has no city and no Scala work: its card shows the work of the headquarters.
        Query.matches(text("virtus germany"), office, germany) ==== true,
        Query.matches(text("scala cli"), office, germany) ==== true,
        Query.matches(text("krakow"), office, germany) ==== false,
        Query.matches(text("virtus poland"), office, germany) ==== false,
      )
    )

  def statusFilter: Property =
    for {
      company <- genEntry("Some Company", poland.code).log("company")
      status  <- Gens.genStatus.log("status")
    } yield {
      val shown = if (company.company.closed.isDefined) Status.Closed.some else workOf(company).map(_.status)
      Query.matches(Query("", status.some, none[EvidenceType]), company, poland) ==== shown.contains(status)
    }

  def closedStatus: Result = {
    val closed = CompanyLocation(
      virtusLab.copy(closed = EvidenceDate.OfYear(EvidenceDate.Year(2023)).some),
      virtusLab.headquarters,
    )
    Result.all(
      List(
        closed.status ==== Status.Closed.some,
        company.status ==== Status.Active.some,
        Query.matches(Query("", Status.Closed.some, none[EvidenceType]), closed, poland) ==== true,
        Query.matches(Query("", Status.Active.some, none[EvidenceType]), closed, poland) ==== false,
        Query.matches(Query("", Status.Closed.some, none[EvidenceType]), company, poland) ==== false,
      )
    )
  }

  def evidenceFilter: Property =
    for {
      company <- genEntry("Some Company", poland.code).log("company")
      kind    <- Gens.genEvidenceType.log("kind")
    } yield Query.matches(Query("", none[Status], kind.some), company, poland) ==== workOf(company).exists(
      _.evidence.kind === kind
    )

  def hasText: Result =
    Result.all(
      List(
        Query.hasText(Query.empty) ==== false,
        Query.hasText(text("   ")) ==== false,
        Query.hasText(Query("", Status.Active.some, EvidenceType.Talk.some)) ==== false,
        Query.hasText(text("a")) ==== true,
        Query.hasText(Query(" zio ", Status.Active.some, none[EvidenceType])) ==== true,
      )
    )

  def isEmpty: Result =
    Result.all(
      List(
        Query.isEmpty(Query.empty) ==== true,
        Query.isEmpty(text("   ")) ==== true,
        Query.isEmpty(text("a")) ==== false,
        Query.isEmpty(Query("", Status.Active.some, none[EvidenceType])) ==== false,
        Query.isEmpty(Query("", none[Status], EvidenceType.Talk.some)) ==== false,
      )
    )
}
