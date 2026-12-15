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
    property("a headquarters in a country that is not in the list is an error", unknownCountry),
    property("an office in a country that is not in the list is an error", unknownOfficeCountry),
    property("the same company two times is an error", duplicateCompany),
    example("the same company name with other letter case or more spaces is the same company", duplicateCompanyByCase),
    example("2 companies with other names and the same slug are an error", duplicateSlug),
    example("a company with 2 locations in one country is an error", duplicateLocation),
    example("a company with no Scala work in any location is an error", noScalaWork),
    example("a company with Scala work only in an office is valid", workOnlyInOffice),
    property("a status that does not agree with the evidence date is an error", statusMismatch),
    example("a status of an office that does not agree with its evidence date is an error", officeStatusMismatch),
    property("a country with no company is an error", unusedCountry),
    example("a country with only an office of a company is used", countryOfOffice),
    property("all errors are reported, not only the first one", allErrors),
    property("country finds a country by its code", countryLookup),
    property("company finds a company by its slug", companyLookup),
    example("each error has a message with the company and the country", messages),
  )

  private val au = Country.Code("au")
  private val nz = Country.Code("nz")

  private def country(code: Country.Code, name: String): Country =
    Country(
      code,
      Country.Name.unsafeFrom(NonBlankString.unsafeFrom(name)),
      Continent.Oceania,
      GeoPoint(GeoPoint.Latitude(-25.0), GeoPoint.Longitude(134.0)),
    )

  private def work(date: EvidenceDate, status: Status): ScalaWork =
    ScalaWork(
      Company.ScalaUse(NonBlankString("Payments backend")),
      Evidence(HttpsUrl.unsafeFrom(Uri("https://example.com/blog/scala")), EvidenceType.EngineeringBlog, date),
      status,
      none[Company.City],
    )

  private def company(name: String, code: Country.Code, date: EvidenceDate, status: Status): Company =
    companyWith(name, code, date, status, Nil)

  private def companyWith(
    name: String,
    code: Country.Code,
    date: EvidenceDate,
    status: Status,
    offices: List[Location.Office],
  ): Company =
    Company(
      Company.Name.unsafeFrom(NonBlankString.unsafeFrom(name)),
      Gens.slugOf(name),
      Location.Headquarters(code, Company.City(NonBlankString("Sydney")), work(date, status).some),
      offices,
      none[EvidenceDate],
    )

  private def office(code: Country.Code): Location.Office = officeWith(code, none[ScalaWork])

  private def officeWith(code: Country.Code, work: Option[ScalaWork]): Location.Office =
    Location.Office(code, none[Company.City], work)

  private val recent =
    EvidenceDate.OfYearMonth(EvidenceDate.Year(2024), EvidenceDate.Month(Month(5)))
  private val old    =
    EvidenceDate.OfYearMonth(EvidenceDate.Year(2019), EvidenceDate.Month(Month(3)))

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
      val other                  = Country.Code("aq")
      val extra                  = company(s"$name 99", other, recent, Status.Active)
      val result                 = Catalog.from(countries, companies :+ extra)
      result.leftMap(_.toList) ==== Left(List(CatalogError.UnknownCountry(extra.name, other)))
    }

  def unknownOfficeCountry: Property =
    for {
      parts <- Gens.genParts.log("parts")
      name  <- Gens.genWords(2).log("name")
    } yield {
      val (countries, companies) = parts
      val other                  = Country.Code("aq")
      val home                   = countries.headOption.map(_.code).getOrElse(au)
      val extra                  = companyWith(s"$name 99", home, recent, Status.Active, List(office(other)))
      val result                 = Catalog.from(countries, companies :+ extra)
      result.leftMap(_.toList) ==== Left(List(CatalogError.UnknownCountry(extra.name, other)))
    }

  def duplicateCompany: Property =
    for {
      parts <- Gens.genParts.log("parts")
    } yield {
      val (countries, companies) = parts
      val first                  = companies.headOption.toList
      Catalog.from(countries, companies ++ first).leftMap(_.toList) ==== Left(
        first.map(c => CatalogError.DuplicateCompany(c.name))
      )
    }

  def duplicateCompanyByCase: Result = {
    val companies = List(
      company("Scala Shop", au, recent, Status.Active),
      company("scala  shop", nz, recent, Status.Active),
    )
    Catalog.from(List(country(au, "Australia"), country(nz, "New Zealand")), companies).leftMap(_.toList) ==== Left(
      List(CatalogError.DuplicateCompany(Company.Name(NonBlankString("scala  shop"))))
    )
  }

  def duplicateSlug: Result = {
    val first  = company("Scala Shop", au, recent, Status.Active)
    val second = company("Scala-Shop Ltd", nz, recent, Status.Active).copy(slug = first.slug)
    val third  = company("Other Shop", nz, recent, Status.Active)
    Catalog
      .from(List(country(au, "Australia"), country(nz, "New Zealand")), List(first, second, third))
      .leftMap(_.toList) ==== Left(List(CatalogError.DuplicateSlug(second.name, first.slug)))
  }

  def duplicateLocation: Result = {
    val inHeadquarters = companyWith("Scala Shop", au, recent, Status.Active, List(office(au)))
    val twoOffices     = companyWith("Other Shop", au, recent, Status.Active, List(office(nz), office(nz)))
    Catalog
      .from(List(country(au, "Australia"), country(nz, "New Zealand")), List(inHeadquarters, twoOffices))
      .leftMap(_.toList) ==== Left(
      List(
        CatalogError.DuplicateLocation(inHeadquarters.name, au),
        CatalogError.DuplicateLocation(twoOffices.name, nz),
      )
    )
  }

  def noScalaWork: Result = {
    val bare = Company(
      Company.Name(NonBlankString("Scala Shop")),
      Company.Slug("scala-shop"),
      Location.Headquarters(au, Company.City(NonBlankString("Sydney")), none[ScalaWork]),
      List(office(nz)),
      none[EvidenceDate],
    )
    Catalog
      .from(List(country(au, "Australia"), country(nz, "New Zealand")), List(bare))
      .leftMap(_.toList) ==== Left(List(CatalogError.NoScalaWork(bare.name)))
  }

  def workOnlyInOffice: Result = {
    val inOffice  = Company(
      Company.Name(NonBlankString("Scala Shop")),
      Company.Slug("scala-shop"),
      Location.Headquarters(au, Company.City(NonBlankString("Sydney")), none[ScalaWork]),
      List(officeWith(nz, work(old, Status.OldEvidence).some)),
      none[EvidenceDate],
    )
    val countries = List(country(au, "Australia"), country(nz, "New Zealand"))
    Catalog.from(countries, List(inOffice)).map(_.companies) ==== Right(List(inOffice))
  }

  def statusMismatch: Property =
    for {
      date  <- Gens.genEvidenceDate.log("date")
      // `closed` is never the status of a work: a closed company has the company field `closed`.
      wrong <- Gen.elementUnsafe(Status.all.filterNot(_ === Status.ofDate(date))).log("wrong")
    } yield {
      val bad = company("Scala Shop", au, date, wrong)
      Catalog.from(List(country(au, "Australia")), List(bad)).leftMap(_.toList) ==== Left(
        List(CatalogError.StatusMismatch(bad.name, au, wrong, date))
      )
    }

  def officeStatusMismatch: Result = {
    val bad = companyWith("Scala Shop", au, recent, Status.Active, List(officeWith(nz, work(old, Status.Active).some)))
    Catalog
      .from(List(country(au, "Australia"), country(nz, "New Zealand")), List(bad))
      .leftMap(_.toList) ==== Left(List(CatalogError.StatusMismatch(bad.name, nz, Status.Active, old)))
  }

  def unusedCountry: Property =
    for {
      parts <- Gens.genParts.log("parts")
    } yield {
      val (countries, companies) = parts
      val unused                 = Country.Code("aq")
      val result                 = Catalog.from(countries :+ country(unused, "Nowhere"), companies)
      result.leftMap(_.toList) ==== Left(List(CatalogError.UnusedCountry(unused)))
    }

  def countryOfOffice: Result = {
    val companies = List(companyWith("Scala Shop", au, recent, Status.Active, List(office(nz))))
    val countries = List(country(au, "Australia"), country(nz, "New Zealand"))
    Catalog.from(countries, companies).map(_.countries) ==== Right(countries)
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
          CatalogError.DuplicateCompany(duplicate.name),
        )
      )
    }

  def countryLookup: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield Result.all(
      catalog.countries.map(c => catalog.country(c.code) ==== Some(c)) :+
        (catalog
          .country(Country.Code("aq"))
          .filter(_ => !catalog.countries.exists(_.code.value === "aq")) ==== None)
    )

  def companyLookup: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
      other   <- Gens.genSlug.filter(slug => !catalog.companies.exists(_.slug === slug)).log("other")
    } yield Result.all(
      catalog.companies.map(c => catalog.company(c.slug) ==== Some(c)) :+ (catalog.company(other) ==== None)
    )

  def messages: Result = {
    val name   = Company.Name(NonBlankString("Scala Shop"))
    val errors = NonEmptyList.of(
      CatalogError.DuplicateCountry(au),
      CatalogError.UnknownCountry(name, nz),
      CatalogError.DuplicateCompany(name),
      CatalogError.DuplicateSlug(name, Company.Slug("scala-shop")),
      CatalogError.DuplicateLocation(name, nz),
      CatalogError.NoScalaWork(name),
      CatalogError.StatusMismatch(name, au, Status.Active, old),
      CatalogError.UnusedCountry(nz),
    )
    errors.map(CatalogError.message).toList ==== List(
      "The country `au` is in `countries` more than one time.",
      "The company `Scala Shop` has the country `nz`, which is not in `countries`.",
      "The company `Scala Shop` is in `companies` more than one time.",
      "The company `Scala Shop` has the slug `scala-shop`, which an earlier company has.",
      "The company `Scala Shop` has more than one location in the country `nz`.",
      "The company `Scala Shop` has no location with `use`, `evidence` and `status`.",
      "The company `Scala Shop` (`au`) has the status `active`, but its evidence date 2019-03 needs the status `old-evidence`.",
      "The country `nz` has no company.",
    )
  }
}
