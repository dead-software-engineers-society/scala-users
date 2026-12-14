package scalausers.directory

import refined4s.types.all.*
import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import scalausers.Gens
import scalausers.model.*
import scalausers.router.Route

object DirectorySpec extends Properties {

  override def tests: List[Test] = List(
    property("places has each country one time, with the number of its companies", placesCounts),
    property("places has the continent with the most companies first, and the countries by name", placesOrder),
    property("the count of a continent is the sum of the counts of its countries", continentSums),
    property("with no filter, the listing of each view has each company of the view one time", listingComplete),
    property("the page of all companies is one list, sorted by company name", allIsSorted),
    property("the continents view has one group for each continent, with a link to the continent", continentsGroups),
    property(
      "a continent page and the countries view have one group for each country, with its flag country",
      countryGroups
    ),
    property("a country page is one list with the companies of that country only", countryPage),
    property("a country with no company in the data gives an empty list", unknownCountry),
    property("the page about the site has no companies", builtWithScala),
    property("the listing has only the companies that match the query, and no empty group", filtered),
    property("size is the number of companies in the listing", sizeOfListing),
    property("matchCounts has the number of matching companies of each country that has a match", matchCounts),
    property("with no search and no filter, matchCounts has the count of each country", matchCountsOfEmptyQuery),
    example("the text of the query finds a company by its name in each view", textExample),
  )

  private def companiesOf(listing: Listing): List[Company] = listing match {
    case Listing.Flat(companies) => companies
    case Listing.Grouped(groups) => groups.flatMap(_.companies)
  }

  private def routesOf(catalog: Catalog): List[Route] =
    List(Route.All, Route.Continents, Route.Countries) ++
      Continent.all.map(Route.ContinentOf.apply) ++ catalog.countries.map(c => Route.CountryOf(c.code))

  private def key(company: Company): (String, String) = (company.name.value.value, company.country.value)

  def placesCounts: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val counts = Directory.places(catalog).flatMap(_.countries)
      Result.all(
        List(
          counts.map(_.country.code.value).sorted ==== catalog.countries.map(_.code.value).sorted,
          Result.all(counts.map(c => c.count ==== catalog.companies.count(_.country === c.country.code))),
          counts.map(_.count).sum ==== catalog.companies.length,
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

  def continentSums: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield Result.all(Directory.places(catalog).map(p => p.count ==== p.countries.map(_.count).sum))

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
        val names = companies.map(c => Search.fold(c.name.value.value))
        Result.all(List(names ==== names.sorted, companies.length ==== catalog.companies.length))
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
                    groups.map(g => Result.assert(g.companies.forall(c => g.country.exists(_.code === c.country))))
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
            Result.assert(companies.forall(_.country === country.code)),
            companies.length ==== catalog.companies.count(_.country === country.code),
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
          .filter(c => status.forall(_ === c.status) && kind.forall(_ === c.evidence.kind))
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
      val expected = catalog
        .companies
        .filter(c => status.forall(_ === c.status) && kind.forall(_ === c.evidence.kind))
        .groupBy(_.country.value)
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
    def country(code: String, name: String, continent: Continent): Country =
      Country(
        CountryCode.unsafeFrom(code),
        CountryName.unsafeFrom(NonBlankString.unsafeFrom(name)),
        continent,
        GeoPoint(Latitude.unsafeFrom(10.0), Longitude.unsafeFrom(10.0)),
      )
    def company(name: String, code: String): Company                       =
      Company(
        CompanyName.unsafeFrom(NonBlankString.unsafeFrom(name)),
        CountryCode.unsafeFrom(code),
        City.unsafeFrom(NonBlankString("City")),
        ScalaUse.unsafeFrom(NonBlankString("Backend services")),
        Evidence(
          HttpsUrl.unsafeFrom(Uri("https://example.com/a")),
          EvidenceType.Talk,
          EvidenceDate.OfMonth(EvidenceYear.unsafeFrom(2024), EvidenceMonth.unsafeFrom(1))
        ),
        Status.Active,
      )
    val result                                                             = Catalog.from(
      List(country("au", "Australia", Continent.Oceania), country("jp", "Japan", Continent.Asia)),
      List(company("Alpha", "au"), company("Beta", "au"), company("Gamma", "jp")),
    )
    result match {
      case Right(catalog) =>
        Result.all(
          List(Route.All, Route.Continents, Route.Countries).map { route =>
            companiesOf(Directory.listing(catalog, route, Query("gam", none[Status], none[EvidenceType])))
              .map(_.name.value.value) ==== List(
              "Gamma"
            )
          } ++ List(
            companiesOf(
              Directory.listing(
                catalog,
                Route.CountryOf(CountryCode.unsafeFrom("au")),
                Query("gam", none[Status], none[EvidenceType])
              )
            ) ==== Nil,
            companiesOf(Directory.listing(catalog, Route.All, Query("japan", none[Status], none[EvidenceType])))
              .map(_.name.value.value) ==== List(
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
}
