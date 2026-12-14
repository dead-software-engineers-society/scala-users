package scalausers.model

import cats.data.NonEmptyList
import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.all.*
import scalausers.Gens

object CatalogSpec extends Properties {

  override def tests: List[Test] = List(
    property("valid countries and companies make a catalog with the same values", valid),
    property("two countries with the same code are an error", duplicateCountry),
    property("a company in a country that is not in the list is an error", unknownCountry),
    property("the same company two times in one country is an error", duplicateCompany),
    example("the same company name with other letter case or more spaces is the same company", duplicateCompanyByCase),
    property("the same company in 2 countries is valid", sameCompanyInTwoCountries),
    property("a status that does not agree with the evidence date is an error", statusMismatch),
    property("a country with no company is an error", unusedCountry),
    property("all errors are reported, not only the first one", allErrors),
    property("country finds a country by its code", countryLookup),
    example("each error has a message with the company and the country", messages),
  )

  private val au = Country.Code.unsafeFrom("au")
  private val nz = Country.Code.unsafeFrom("nz")

  private def country(code: Country.Code, name: String): Country =
    Country(
      code,
      Country.Name.unsafeFrom(NonBlankString.unsafeFrom(name)),
      Continent.Oceania,
      GeoPoint(GeoPoint.Latitude.unsafeFrom(-25.0), GeoPoint.Longitude.unsafeFrom(134.0)),
    )

  private def company(name: String, code: Country.Code, date: EvidenceDate, status: Status): Company =
    Company(
      Company.Name.unsafeFrom(NonBlankString.unsafeFrom(name)),
      code,
      Company.City.unsafeFrom(NonBlankString("Sydney")),
      Company.ScalaUse.unsafeFrom(NonBlankString("Payments backend")),
      Evidence(HttpsUrl.unsafeFrom(Uri("https://example.com/blog/scala")), EvidenceType.EngineeringBlog, date),
      status,
    )

  private val recent =
    EvidenceDate.OfMonth(EvidenceDate.Year.unsafeFrom(2024), EvidenceDate.Month(Month(5)))
  private val old    =
    EvidenceDate.OfMonth(EvidenceDate.Year.unsafeFrom(2019), EvidenceDate.Month(Month(3)))

  def valid: Property =
    for {
      parts <- Gens.genParts.log("parts")
    } yield {
      val (countries, companies) = parts
      Catalog.from(countries, companies).map(catalog => (catalog.countries, catalog.companies)) ==== Right(
        (countries, companies)
      )
    }

  def duplicateCountry: Property =
    for {
      parts <- Gens.genParts.log("parts")
    } yield {
      val (countries, companies) = parts
      val first                  = countries.headOption.toList
      Catalog.from(first ++ countries, companies).leftMap(_.toList) ==== Left(
        first.map(c => CatalogError.DuplicateCountry(c.code))
      )
    }

  def unknownCountry: Property =
    for {
      parts <- Gens.genParts.log("parts")
      name  <- Gens.genWords(2).log("name")
    } yield {
      val (countries, companies) = parts
      val other                  = Country.Code.unsafeFrom("zz")
      val extra                  = company(s"$name 99", other, recent, Status.Active)
      val result                 =
        Catalog.from(countries.filterNot(_.code === other), companies.filterNot(_.country === other) :+ extra)
      result.leftMap(_.toList) ==== Left(List(CatalogError.UnknownCountry(extra.name, other)))
    }

  def duplicateCompany: Property =
    for {
      parts <- Gens.genParts.log("parts")
    } yield {
      val (countries, companies) = parts
      val first                  = companies.headOption.toList
      Catalog.from(countries, companies ++ first).leftMap(_.toList) ==== Left(
        first.map(c => CatalogError.DuplicateCompany(c.name, c.country))
      )
    }

  def duplicateCompanyByCase: Result = {
    val companies = List(
      company("Scala Shop", au, recent, Status.Active),
      company("scala  shop", au, recent, Status.Active),
    )
    Catalog.from(List(country(au, "Australia")), companies).leftMap(_.toList) ==== Left(
      List(CatalogError.DuplicateCompany(Company.Name.unsafeFrom(NonBlankString("scala  shop")), au))
    )
  }

  def sameCompanyInTwoCountries: Property =
    for {
      name <- Gens.genWords(2).log("name")
    } yield {
      val companies = List(company(name, au, recent, Status.Active), company(name, nz, old, Status.OldEvidence))
      val countries = List(country(au, "Australia"), country(nz, "New Zealand"))
      Catalog.from(countries, companies).map(_.companies) ==== Right(companies)
    }

  def statusMismatch: Property =
    for {
      date <- Gens.genEvidenceDate.log("date")
    } yield {
      val wrong = Status.ofDate(date) match {
        case Status.Active => Status.OldEvidence
        case Status.OldEvidence => Status.Active
      }
      val bad   = company("Scala Shop", au, date, wrong)
      Catalog.from(List(country(au, "Australia")), List(bad)).leftMap(_.toList) ==== Left(
        List(CatalogError.StatusMismatch(bad.name, au, wrong, date))
      )
    }

  def unusedCountry: Property =
    for {
      parts <- Gens.genParts.log("parts")
    } yield {
      val (countries, companies) = parts
      val unused                 = Country.Code.unsafeFrom("zz")
      val result                 = Catalog.from(
        countries.filterNot(_.code === unused) :+ country(unused, "Nowhere"),
        companies.filterNot(_.country === unused),
      )
      result.leftMap(_.toList) ==== Left(List(CatalogError.UnusedCountry(unused)))
    }

  def allErrors: Property =
    for {
      name <- Gens.genWords(2).log("name")
    } yield {
      val unknown   = company(name, nz, recent, Status.Active)
      val mismatch  = company(s"$name 2", au, old, Status.Active)
      val duplicate = company(s"$name 3", au, recent, Status.Active)
      val result    = Catalog.from(List(country(au, "Australia")), List(unknown, mismatch, duplicate, duplicate))
      result.leftMap(_.toList.toSet) ==== Left(
        Set(
          CatalogError.UnknownCountry(unknown.name, nz),
          CatalogError.StatusMismatch(mismatch.name, au, Status.Active, old),
          CatalogError.DuplicateCompany(duplicate.name, au),
        )
      )
    }

  def countryLookup: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield Result.all(
      catalog.countries.map(c => catalog.country(c.code) ==== Some(c)) :+
        (catalog
          .country(Country.Code.unsafeFrom("zz"))
          .filter(_ => !catalog.countries.exists(_.code.value === "zz")) ==== None)
    )

  def messages: Result = {
    val name   = Company.Name.unsafeFrom(NonBlankString("Scala Shop"))
    val errors = NonEmptyList.of(
      CatalogError.DuplicateCountry(au),
      CatalogError.UnknownCountry(name, nz),
      CatalogError.DuplicateCompany(name, au),
      CatalogError.StatusMismatch(name, au, Status.Active, old),
      CatalogError.UnusedCountry(nz),
    )
    errors.map(CatalogError.message).toList ==== List(
      "The country `au` is in `countries` more than one time.",
      "The company `Scala Shop` has the country `nz`, which is not in `countries`.",
      "The company `Scala Shop` is in the country `au` more than one time.",
      "The company `Scala Shop` (`au`) has the status `active`, but its evidence date 2019-03 needs the status `old-evidence`.",
      "The country `nz` has no company.",
    )
  }
}
