package scalausers.directory

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import extras.render.syntax.*
import scalausers.model.*
import scalausers.router.Route

/** A country with the number of its companies. */
final case class CountryCount(country: Country, count: Int) derives Eq

/** A continent with the number of its companies, and its countries in the order of their names. */
final case class ContinentCount(continent: Continent, count: Int, countries: List[CountryCount]) derives Eq

/** A group of companies with a heading: a continent or a country. `route` is the page of the group. */
final case class CompanyGroup(title: String, route: Route, country: Option[Country], companies: List[Company])
    derives Eq

/** The companies of a page: one list, or groups with headings. */
enum Listing derives Eq {
  case Flat(companies: List[Company])
  case Grouped(groups: List[CompanyGroup])
}

/** The pure logic of the pages: which companies a page shows, in which groups, and the counts. */
object Directory {

  /** The index of places: each continent that has countries, with the most companies first, and its
    * countries in the order of their names. The counts ignore the search and the filters.
    */
  def places(catalog: Catalog): List[ContinentCount] = {
    val counts = catalog.companies.groupMapReduce(_.country)(_ => 1)(_ + _)
    Continent
      .all
      .flatMap { continent =>
        val countries = catalog
          .countries
          .filter(_.continent === continent)
          .sortBy(_.name.value.value)
          .map(country => CountryCount(country, counts.getOrElse(country.code, 0)))
        Option.when(countries.nonEmpty)(ContinentCount(continent, countries.map(_.count).sum, countries))
      }
      .sortBy(place => -place.count)
  }

  /** The companies that belong to a page, before the search and the filters. */
  def inScope(catalog: Catalog, route: Route): List[Company] = route match {
    case Route.All | Route.Continents | Route.Countries =>
      catalog.companies
    case Route.ContinentOf(continent) =>
      val codes = catalog.countries.filter(_.continent === continent).map(_.code).toSet
      catalog.companies.filter(company => codes.contains(company.country))
    case Route.CountryOf(code) =>
      catalog.companies.filter(_.country === code)
    // The page about the site lists no companies.
    case Route.BuiltWithScala =>
      Nil
  }

  /** The companies of `companies` that match the query. */
  private def matching(catalog: Catalog, companies: List[Company], query: Query): List[Company] = {
    val countryOf = catalog.countries.map(country => country.code -> country).toMap
    companies.filter(company =>
      countryOf.get(company.country).exists(country => Query.matches(query, company, country))
    )
  }

  /** The number of companies of each country that match the query, from all companies of the catalog.
    * A country with no company that matches is not in the result.
    */
  def matchCounts(catalog: Catalog, query: Query): Map[Country.Code, Int] =
    matching(catalog, catalog.companies, query).groupMapReduce(_.country)(_ => 1)(_ + _)

  private def sorted(companies: List[Company]): List[Company] =
    companies.sortBy(company => (Search.fold(company.name.value.value), company.country.value))

  /** The companies of a page that match the query, in the order of their names. A group with no company
    * that matches is not in the result.
    */
  def listing(catalog: Catalog, route: Route, query: Query): Listing = {
    val countryOf = catalog.countries.map(country => country.code -> country).toMap
    val matching  = sorted(Directory.matching(catalog, inScope(catalog, route), query))

    def byCountry(countries: List[Country]): List[CompanyGroup] =
      countries.sortBy(_.name.value.value).flatMap { country =>
        val companies = matching.filter(_.country === country.code)
        Option.when(companies.nonEmpty)(
          CompanyGroup(country.name.render, Route.CountryOf(country.code), country.some, companies)
        )
      }

    route match {
      case Route.All | Route.CountryOf(_) | Route.BuiltWithScala =>
        Listing.Flat(matching)
      case Route.Continents =>
        Listing.Grouped(places(catalog).flatMap { place =>
          val companies =
            matching.filter(company => countryOf.get(company.country).exists(_.continent === place.continent))
          Option.when(companies.nonEmpty)(
            CompanyGroup(Continent.name(place.continent), Route.ContinentOf(place.continent), none[Country], companies)
          )
        })
      case Route.ContinentOf(continent) =>
        Listing.Grouped(byCountry(catalog.countries.filter(_.continent === continent)))
      case Route.Countries =>
        Listing.Grouped(byCountry(catalog.countries))
    }
  }

  def size(listing: Listing): Int = listing match {
    case Listing.Flat(companies) => companies.length
    case Listing.Grouped(groups) => groups.map(_.companies.length).sum
  }
}
