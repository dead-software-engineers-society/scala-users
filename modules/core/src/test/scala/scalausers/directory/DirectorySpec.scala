package scalausers.directory

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.all.*
import scalausers.Gens
import scalausers.model.*
import scalausers.router.Route

object DirectorySpec extends Properties {

  override def tests: List[Test] = List(
    property("places has each country one time, with the number of the companies with a location in it", placesCounts),
    property("places has the continent with the most companies first, and the countries by name", placesOrder),
    property("the count of a continent is the number of the companies with a location in it", continentCounts),
    property("with no filter, the listing of each view has each company of the view one time", listingComplete),
    property("the page of all companies is one list of each company in its headquarters, sorted by name", allIsSorted),
    property("the continents view has each company one time in each continent where it has a location", continentsOnce),
    property("the continents view has one group for each continent, with a link to the continent", continentsGroups),
    property(
      "a continent page and the countries view have one group for each country, with its flag country",
      countryGroups
    ),
    property("a country page is one list with each company that has a location in that country", countryPage),
    property("a country with no company in the data gives an empty list", unknownCountry),
    property("the page about the site has no companies", builtWithScala),
    property("the listing has only the companies that match the query, and no empty group", filtered),
    property("size is the number of companies in the listing", sizeOfListing),
    property("matchCounts has the number of matching companies of each country that has a match", matchCounts),
    property("with no search and no filter, matchCounts has the count of each country", matchCountsOfEmptyQuery),
    example("the text of the query finds a company by its name in each view", textExample),
    example("a company is in the views of its headquarters and of each of its offices", officeExample),
    property(
      "a company page has the headquarters first, then the offices with Scala work, and the other offices are in otherOffices",
      companyPage
    ),
    property("a slug that no company has gives an empty company page", unknownCompany),
    example(
      "the offices of a company page are in the order of the country names, and the other offices are in groups by continent",
      companyPageExample
    ),
  )

  private def companiesOf(listing: Listing): List[CompanyLocation] = listing match {
    case Listing.Flat(companies) => companies
    case Listing.Grouped(groups) => groups.flatMap(_.companies)
  }

  private def routesOf(catalog: Catalog): List[Route] =
    List(Route.All, Route.Continents, Route.Countries) ++
      Continent.all.map(Route.ContinentOf.apply) ++ catalog.countries.map(c => Route.CountryOf(c.code))

  private def key(entry: CompanyLocation): (String, String) =
    (entry.company.name.value.value, entry.location.country.value)

  /** True when the card of the entry shows the status, and its Scala work has the kind. */
  private def workMatches(entry: CompanyLocation, status: Option[Status], kind: Option[EvidenceType]): Boolean =
    status.forall(entry.status.contains) && entry.work.exists {
      case (_, work) => kind.forall(_ === work.evidence.kind)
    }

  private def continentOf(catalog: Catalog, code: Country.Code): Option[String] =
    catalog.country(code).map(country => Continent.name(country.continent))

  def placesCounts: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val counts = Directory.places(catalog).flatMap(_.countries)
      Result.all(
        List(
          counts.map(_.country.code.value).sorted ==== catalog.countries.map(_.code.value).sorted,
          Result.all(
            counts.map(c => c.count ==== catalog.companies.count(_.locations.exists(_.country === c.country.code)))
          ),
          counts.map(_.count).sum ==== Directory.entries(catalog).length,
        )
      )
    }

  def placesOrder: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val places = Directory.places(catalog)
      Result.all(
        List(
          places.map(_.count) ==== places.map(_.count).sorted.reverse,
          Result.all(
            places.map(p =>
              p.countries.map(_.country.name.value.value) ==== p.countries.map(_.country.name.value.value).sorted
            )
          ),
          Result.all(places.map(p => Result.assert(p.countries.forall(_.country.continent === p.continent)))),
          places.map(_.continent).distinct.length ==== places.length,
        )
      )
    }

  def continentCounts: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield Result.all(Directory.places(catalog).map { place =>
      val expected =
        catalog
          .companies
          .count(
            _.locations
              .exists(location => continentOf(catalog, location.country).contains(Continent.name(place.continent)))
          )
      Result.all(
        List(place.count ==== expected, Result.assert(place.count <= place.countries.map(_.count).sum))
      )
    })

  def continentsOnce: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val pairs    = Directory
        .inScope(catalog, Route.Continents)
        .map(entry => (continentOf(catalog, entry.location.country), entry.company.name.value.value))
      val expected = catalog
        .companies
        .flatMap(company =>
          company.locations.map(location => (continentOf(catalog, location.country), company.name.value.value)).distinct
        )
      pairs.sorted ==== expected.sorted
    }

  def listingComplete: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield Result.all(routesOf(catalog).map { route =>
      val expected = Directory.inScope(catalog, route).map(key).sorted
      (companiesOf(Directory.listing(catalog, route, Query.empty)).map(key).sorted ==== expected).log(route.toString)
    })

  def allIsSorted: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield Directory.listing(catalog, Route.All, Query.empty) match {
      case Listing.Flat(companies) =>
        val names = companies.map(c => Search.fold(c.company.name.value.value))
        Result.all(
          List(
            names ==== names.sorted,
            companies.length ==== catalog.companies.length,
            Result.assert(companies.forall(_.location.isHeadquarters)).log("an entry that is not a headquarters"),
          )
        )
      case Listing.Grouped(_) => Result.failure.log("The page of all companies must be one list")
    }

  def continentsGroups: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield Directory.listing(catalog, Route.Continents, Query.empty) match {
      case Listing.Grouped(groups) =>
        val places = Directory.places(catalog)
        Result.all(
          List(
            groups.map(_.title) ==== places.map(p => Continent.name(p.continent)),
            groups.map(_.route) ==== places.map(p => Route.ContinentOf(p.continent)),
            groups.map(_.country) ==== places.map(_ => None),
            groups.map(_.companies.length) ==== places.map(_.count),
          )
        )
      case Listing.Flat(_) => Result.failure.log("The continents view must have groups")
    }

  def countryGroups: Property =
    for {
      catalog   <- Gens.genCatalog.log("catalog")
      continent <- Gens.genContinent.log("continent")
    } yield {
      def check(route: Route, countries: List[Country]): Result =
        Directory.listing(catalog, route, Query.empty) match {
          case Listing.Grouped(groups) =>
            val sorted = countries.sortBy(_.name.value.value)
            Result
              .all(
                List(
                  groups.map(_.country) ==== sorted.map(Some(_)),
                  groups.map(_.title) ==== sorted.map(_.name.value.value),
                  groups.map(_.route) ==== sorted.map(c => Route.CountryOf(c.code)),
                  Result.all(
                    groups
                      .map(g => Result.assert(g.companies.forall(c => g.country.exists(_.code === c.location.country))))
                  ),
                )
              )
              .log(route.toString)
          case Listing.Flat(_) => Result.failure.log(s"${route.toString} must have groups")
        }
      Result.all(
        List(
          check(Route.Countries, catalog.countries),
          check(Route.ContinentOf(continent), catalog.countries.filter(_.continent === continent)),
        )
      )
    }

  def countryPage: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
      country <- Gen.elementUnsafe(catalog.countries).log("country")
    } yield Directory.listing(catalog, Route.CountryOf(country.code), Query.empty) match {
      case Listing.Flat(companies) =>
        Result.all(
          List(
            Result.assert(companies.forall(_.location.country === country.code)),
            companies.length ==== catalog.companies.count(_.locations.exists(_.country === country.code)),
          )
        )
      case Listing.Grouped(_) => Result.failure.log("A country page must be one list")
    }

  def unknownCountry: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
      code    <- Gens.genCountryCode.filter(code => !catalog.countries.exists(_.code === code)).log("code")
    } yield Result.all(
      List(
        Directory.listing(catalog, Route.CountryOf(code), Query.empty) ==== Listing.Flat(Nil),
        Directory.inScope(catalog, Route.CountryOf(code)) ==== Nil,
      )
    )

  def filtered: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
      status  <- Gens.genStatus.option.log("status")
      kind    <- Gens.genEvidenceType.option.log("kind")
    } yield {
      val query = Query("", status, kind)
      Result.all(routesOf(catalog).map { route =>
        val listing  = Directory.listing(catalog, route, query)
        val expected = Directory
          .inScope(catalog, route)
          .filter(workMatches(_, status, kind))
          .map(key)
          .sorted
        val noEmpty  = listing match {
          case Listing.Flat(_) => Result.success
          case Listing.Grouped(groups) => Result.assert(groups.forall(_.companies.nonEmpty)).log("empty group")
        }
        Result.all(List(companiesOf(listing).map(key).sorted ==== expected, noEmpty)).log(route.toString)
      })
    }

  def sizeOfListing: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
      status  <- Gens.genStatus.option.log("status")
    } yield Result.all(routesOf(catalog).map { route =>
      val listing = Directory.listing(catalog, route, Query("", status, none[EvidenceType]))
      Directory.size(listing) ==== companiesOf(listing).length
    })

  def matchCounts: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
      status  <- Gens.genStatus.option.log("status")
      kind    <- Gens.genEvidenceType.option.log("kind")
    } yield {
      val counts   = Directory.matchCounts(catalog, Query("", status, kind))
      val expected = Directory
        .entries(catalog)
        .filter(workMatches(_, status, kind))
        .groupBy(_.location.country.value)
        .map { case (code, companies) => code -> companies.length }
      Result.all(
        List(
          counts.map { case (code, count) => code.value -> count } ==== expected,
          Result.assert(counts.values.forall(_ > 0)).log("a country with no match is in the result"),
        )
      )
    }

  def matchCountsOfEmptyQuery: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val expected =
        Directory.places(catalog).flatMap(_.countries).map(place => place.country.code.value -> place.count).toMap
      Directory.matchCounts(catalog, Query.empty).map { case (code, count) => code.value -> count } ==== expected
    }

  def textExample: Result = {
    def company(name: String, code: String): Company =
      DirectorySpec.company(name, code, Nil)

    val result = Catalog.from(
      List(country("au", "Australia", Continent.Oceania), country("jp", "Japan", Continent.Asia)),
      List(company("Alpha", "au"), company("Beta", "au"), company("Gamma", "jp")),
    )

    result match {
      case Right(catalog) =>
        Result.all(
          List(Route.All, Route.Continents, Route.Countries).map { route =>
            companiesOf(Directory.listing(catalog, route, Query("gam", none[Status], none[EvidenceType])))
              .map(_.company.name.value.value) ==== List(
              "Gamma"
            )
          } ++ List(
            companiesOf(
              Directory.listing(
                catalog,
                Route.CountryOf(Country.Code("au")),
                Query("gam", none[Status], none[EvidenceType])
              )
            ) ==== Nil,
            companiesOf(Directory.listing(catalog, Route.All, Query("japan", none[Status], none[EvidenceType])))
              .map(_.company.name.value.value) ==== List(
              "Gamma"
            ),
          )
        )
      case Left(errors) => Result.failure.log(errors.toList.mkString(", "))
    }
  }

  def builtWithScala: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield Result.all(
      List(
        Directory.inScope(catalog, Route.BuiltWithScala) ==== Nil,
        Directory.listing(catalog, Route.BuiltWithScala, Query.empty) ==== Listing.Flat(Nil),
      )
    )

  private val talk2024 =
    ScalaWork(
      Company.ScalaUse(NonBlankString("Backend services")),
      Evidence(
        HttpsUrl.unsafeFrom(Uri("https://example.com/a")),
        EvidenceType.Talk,
        EvidenceDate.OfYearMonth(EvidenceDate.Year(2024), EvidenceDate.Month(Month(1))),
      ),
      Status.Active,
      none[Company.City],
    )

  private def company(name: String, code: String, offices: List[Location.Office]): Company =
    Company(
      Company.Name.unsafeFrom(NonBlankString.unsafeFrom(name)),
      Gens.slugOf(name),
      Location.Headquarters(Country.Code.unsafeFrom(code), Company.City(NonBlankString("City")), talk2024.some),
      offices,
      none[EvidenceDate],
    )

  def companyPage: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield Result.all(catalog.companies.map { company =>
      val cards  = Directory.inScope(catalog, Route.CompanyOf(company.slug))
      val others = Directory.otherOffices(catalog, company).flatMap(_.offices.map(_.country.code))
      Result
        .all(
          List(
            cards.map(_.company) ==== cards.as(company),
            cards.headOption.map(_.location) ==== Some(company.headquarters),
            Result.assert(cards.drop(1).forall(card => !card.location.isHeadquarters && card.location.work.nonEmpty)),
            (cards.map(_.location.country) ++ others)
              .sortBy(_.value) ==== company.locations.map(_.country).sortBy(_.value),
            Directory.countriesOf(company) ==== company.locations.map(_.country).toSet,
            Directory.listing(catalog, Route.CompanyOf(company.slug), Query.empty) ==== Listing.Flat(cards),
          )
        )
        .log(company.name.value.value)
    })

  def unknownCompany: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
      slug    <- Gens.genSlug.filter(slug => !catalog.companies.exists(_.slug === slug)).log("slug")
    } yield Result.all(
      List(
        Directory.inScope(catalog, Route.CompanyOf(slug)) ==== Nil,
        Directory.listing(catalog, Route.CompanyOf(slug), Query.empty) ==== Listing.Flat(Nil),
      )
    )

  def companyPageExample: Result = {
    def office(code: String, city: Option[String], work: Option[ScalaWork]): Location.Office =
      Location.Office(
        Country.Code.unsafeFrom(code),
        city.map(name => Company.City.unsafeFrom(NonBlankString.unsafeFrom(name))),
        work,
      )
    val alpha                                                                                = company(
      "Alpha",
      "au",
      List(
        office("de", none[String], none[ScalaWork]),
        office("fr", none[String], none[ScalaWork]),
        office("gb", "London".some, talk2024.some),
        office("jp", "Tokyo".some, none[ScalaWork]),
        office("nz", "Auckland".some, talk2024.some),
      ),
    )
    val countries                                                                            = List(
      country("au", "Australia", Continent.Oceania),
      country("de", "Germany", Continent.Europe),
      country("fr", "France", Continent.Europe),
      country("gb", "United Kingdom", Continent.Europe),
      country("jp", "Japan", Continent.Asia),
      country("nz", "New Zealand", Continent.Oceania),
    )
    Catalog.from(countries, List(alpha)) match {
      case Right(catalog) =>
        Result.all(
          List(
            Directory.workCards(catalog, alpha).map(_.location.country.value) ==== List("au", "nz", "gb"),
            Directory.inScope(catalog, Route.CompanyOf(alpha.slug)) ==== Directory.workCards(catalog, alpha),
            Directory
              .otherOffices(catalog, alpha)
              .map(group =>
                group.continent -> group.offices.map(place => (place.country.code.value, place.city.map(_.value.value)))
              ) ==== List(
              Continent.Europe -> List("fr" -> none[String], "de" -> none[String]),
              Continent.Asia   -> List("jp" -> "Tokyo".some),
            ),
          )
        )
      case Left(errors) => Result.failure.log(errors.toList.mkString(", "))
    }
  }

  private def country(code: String, name: String, continent: Continent): Country =
    Country(
      Country.Code.unsafeFrom(code),
      Country.Name.unsafeFrom(NonBlankString.unsafeFrom(name)),
      continent,
      GeoPoint(GeoPoint.Latitude(10.0), GeoPoint.Longitude(10.0)),
    )

  def officeExample: Result = {
    val jp     = Country.Code("jp")
    val alpha  = company("Alpha", "au", List(Location.Office(jp, none[Company.City], none[ScalaWork])))
    val result = Catalog.from(
      List(country("au", "Australia", Continent.Oceania), country("jp", "Japan", Continent.Asia)),
      List(alpha, company("Beta", "au", Nil), company("Gamma", "jp", Nil)),
    )

    result match {
      case Right(catalog) =>
        def names(route: Route, query: Query): List[(String, String)] =
          companiesOf(Directory.listing(catalog, route, query)).map(key)
        val places                                                    = Directory.places(catalog)
        Result.all(
          List(
            names(Route.CountryOf(jp), Query.empty) ==== List("Alpha" -> "jp", "Gamma" -> "jp"),
            names(Route.All, Query.empty) ==== List("Alpha" -> "au", "Beta" -> "au", "Gamma" -> "jp"),
            // Asia and Oceania have 2 companies each, so they are in the order of `Continent.all`.
            names(Route.Continents, Query.empty) ==== List(
              "Alpha" -> "jp",
              "Gamma" -> "jp",
              "Alpha" -> "au",
              "Beta"  -> "au",
            ),
            names(Route.Countries, Query.empty) ==== List(
              "Alpha" -> "au",
              "Beta"  -> "au",
              "Alpha" -> "jp",
              "Gamma" -> "jp",
            ),
            // The office in Japan has no Scala work, so its card shows the work of the headquarters in Australia.
            names(Route.CountryOf(jp), Query("talk", Status.Active.some, EvidenceType.Talk.some)) ==== List(
              "Alpha" -> "jp",
              "Gamma" -> "jp",
            ),
            places.map(place => (place.continent, place.count)) ==== List(Continent.Asia -> 2, Continent.Oceania -> 2),
            places.flatMap(_.countries).map(place => place.country.code.value -> place.count) ==== List(
              "jp" -> 2,
              "au" -> 2,
            ),
            Directory.matchCounts(catalog, Query("alpha", none[Status], none[EvidenceType])) ==== Map(
              Country.Code("au") -> 1,
              jp                 -> 1,
            ),
          )
        )
      case Left(errors) => Result.failure.log(errors.toList.mkString(", "))
    }
  }
}
