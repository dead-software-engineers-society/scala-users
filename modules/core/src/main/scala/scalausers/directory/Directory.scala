package scalausers.directory

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import extras.render.syntax.*
import scalausers.model.*
import scalausers.router.Route

/** A country with the number of the companies that have a location in it. */
final case class CountryCount(country: Country, count: Int) derives Eq

/** A continent with the number of the companies that have a location in it, and its countries in the order of their
  * names. A company with locations in 2 countries of the continent counts one time for the continent.
  */
final case class ContinentCount(continent: Continent, count: Int, countries: List[CountryCount]) derives Eq

/** A group of companies with a heading: a continent or a country. `route` is the page of the group. */
final case class CompanyGroup(title: String, route: Route, country: Option[Country], companies: List[CompanyLocation])
    derives Eq

/** An office of a company with no Scala work of its own, for the list of the company page. */
final case class OfficePlace(country: Country, city: Option[Company.City]) derives Eq

/** The offices of a company on one continent, in the order of the names of their countries. */
final case class OfficeGroup(continent: Continent, offices: List[OfficePlace]) derives Eq

/** The companies of a page: one list, or groups with headings. */
enum Listing derives Eq {
  case Flat(companies: List[CompanyLocation])
  case Grouped(groups: List[CompanyGroup])
}

/** The pure logic of the pages: which companies a page shows, in which groups, and the counts. */
object Directory {

  /** Each company in each of its locations. */
  def entries(catalog: Catalog): List[CompanyLocation] =
    catalog.companies.flatMap(company => company.locations.map(CompanyLocation(company, _)))

  private def continentOf(catalog: Catalog): Map[Country.Code, Continent] =
    catalog.countries.map(country => country.code -> country.continent).toMap

  /** Each company one time in each continent where it has a location: in the first of its locations there. */
  private def byContinent(catalog: Catalog): List[(Continent, CompanyLocation)] = {
    val continents = continentOf(catalog)
    entries(catalog)
      .flatMap(entry => continents.get(entry.location.country).map(_ -> entry))
      .distinctBy { case (continent, entry) => (continent, entry.company.name.value.value) }
  }

  /** The index of places: each continent that has countries, with the most companies first, and its
    * countries in the order of their names. The counts ignore the search and the filters.
    */
  def places(catalog: Catalog): List[ContinentCount] = {
    val counts     = entries(catalog).groupMapReduce(_.location.country)(_ => 1)(_ + _)
    val continents = byContinent(catalog).groupMapReduce(_._1)(_ => 1)(_ + _)
    Continent
      .all
      .flatMap { continent =>
        val countries = catalog
          .countries
          .filter(_.continent === continent)
          .sortBy(_.name.value.value)
          .map(country => CountryCount(country, counts.getOrElse(country.code, 0)))
        Option.when(countries.nonEmpty)(ContinentCount(continent, continents.getOrElse(continent, 0), countries))
      }
      .sortBy(place => -place.count)
  }

  private def countryName(catalog: Catalog, code: Country.Code): String =
    catalog.country(code).fold(code.value)(_.name.value.value)

  /** The cards of a company page: the headquarters, then each office with its own Scala work, in the order of the
    * names of their countries.
    */
  def workCards(catalog: Catalog, company: Company): List[CompanyLocation] =
    CompanyLocation(company, company.headquarters) ::
      company
        .offices
        .filter(_.work.isDefined)
        .sortBy(office => countryName(catalog, office.country))
        .map(CompanyLocation(company, _))

  /** The offices of a company with no Scala work of their own, in groups by continent, in the order of
    * [[Continent.all]]. A continent with no such office is not in the result.
    */
  def otherOffices(catalog: Catalog, company: Company): List[OfficeGroup] = {
    val places = company
      .offices
      .filter(_.work.isEmpty)
      .flatMap(office => catalog.country(office.country).map(OfficePlace(_, office.city)))
      .sortBy(_.country.name.value.value)
    Continent.all.flatMap { continent =>
      val offices = places.filter(_.country.continent === continent)
      Option.when(offices.nonEmpty)(OfficeGroup(continent, offices))
    }
  }

  /** The countries where a company has its headquarters or an office. */
  def countriesOf(company: Company): Set[Country.Code] = company.locations.map(_.country).toSet

  /** The companies that belong to a page, before the search and the filters. The page of all companies has each
    * company one time, in its headquarters. The continents view has each company one time in each continent. A
    * company page has the cards of [[workCards]].
    */
  def inScope(catalog: Catalog, route: Route): List[CompanyLocation] = route match {
    case Route.All =>
      catalog.companies.map(company => CompanyLocation(company, company.headquarters))
    case Route.Continents =>
      byContinent(catalog).map(_._2)
    case Route.Countries =>
      entries(catalog)
    case Route.ContinentOf(continent) =>
      val codes = catalog.countries.filter(_.continent === continent).map(_.code).toSet
      entries(catalog).filter(entry => codes.contains(entry.location.country))
    case Route.CountryOf(code) =>
      entries(catalog).filter(_.location.country === code)
    case Route.CompanyOf(slug) =>
      catalog.company(slug).toList.flatMap(workCards(catalog, _))
    // The page about the site lists no companies.
    case Route.BuiltWithScala =>
      Nil
  }

  /** The entries of `companies` that match the query. */
  private def matching(catalog: Catalog, companies: List[CompanyLocation], query: Query): List[CompanyLocation] = {
    val countryOf = catalog.countries.map(country => country.code -> country).toMap
    companies.filter(entry =>
      countryOf.get(entry.location.country).exists(country => Query.matches(query, entry, country))
    )
  }

  /** The number of companies with a location in each country that match the query, from all locations of the
    * catalog. A country with no company that matches is not in the result.
    */
  def matchCounts(catalog: Catalog, query: Query): Map[Country.Code, Int] =
    matching(catalog, entries(catalog), query).groupMapReduce(_.location.country)(_ => 1)(_ + _)

  private def sorted(companies: List[CompanyLocation]): List[CompanyLocation] =
    companies.sortBy(entry => (Search.fold(entry.company.name.value.value), entry.location.country.value))

  /** The companies of a page that match the query, in the order of their names. A group with no company
    * that matches is not in the result.
    */
  def listing(catalog: Catalog, route: Route, query: Query): Listing = {
    val continents = continentOf(catalog)
    val found      = Directory.matching(catalog, inScope(catalog, route), query)
    val matching   = sorted(found)

    def byCountry(countries: List[Country]): List[CompanyGroup] =
      countries.sortBy(_.name.value.value).flatMap { country =>
        val companies = matching.filter(_.location.country === country.code)
        Option.when(companies.nonEmpty)(
          CompanyGroup(country.name.render, Route.CountryOf(country.code), country.some, companies)
        )
      }

    route match {
      case Route.All | Route.CountryOf(_) | Route.BuiltWithScala =>
        Listing.Flat(matching)
      // The headquarters stays first.
      case Route.CompanyOf(_) =>
        Listing.Flat(found)
      case Route.Continents =>
        Listing.Grouped(places(catalog).flatMap { place =>
          val companies = matching.filter(entry => continents.get(entry.location.country).contains(place.continent))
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
