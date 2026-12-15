package scalausers.router

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import extras.render.syntax.*
import scalausers.model.{Company, Continent, Country}

/** The pages of the site. Each one has its own hash, so that a link opens it directly. */
enum Route derives Eq {

  /** All companies on one page, at `#/`. */
  case All

  /** The companies in groups by continent, at `#/continents`. */
  case Continents

  /** One continent, for example `#/continent/europe`. */
  case ContinentOf(continent: Continent)

  /** The companies in groups by country, at `#/countries`. */
  case Countries

  /** One country, for example `#/country/au`. */
  case CountryOf(country: Country.Code)

  /** One company with its headquarters and its offices, for example `#/company/x-twitter`. */
  case CompanyOf(slug: Company.Slug)

  /** The page about how this website is built with Scala, at `#/built-with-scala`. */
  case BuiltWithScala
}

object Route {

  def render(route: Route): String = route match {
    case Route.All => "#/"
    case Route.Continents => "#/continents"
    case Route.ContinentOf(continent) => s"#/continent/${Continent.slug(continent)}"
    case Route.Countries => "#/countries"
    case Route.CountryOf(country) => s"#/country/${country.render}"
    case Route.CompanyOf(slug) => s"#/company/${slug.render}"
    case Route.BuiltWithScala => "#/built-with-scala"
  }

  /** Parses a hash, with or without `#`. An empty hash is [[Route.All]]. Upper case is accepted. */
  def parse(hash: String): Option[Route] = {
    val segments = hash.stripPrefix("#").split('/').toList.map(_.trim.toLowerCase).filter(_.nonEmpty)
    segments match {
      case Nil => Route.All.some
      case List("continents") => Route.Continents.some
      case List("continent", slug) => Continent.fromSlug(slug).map(Route.ContinentOf.apply)
      case List("countries") => Route.Countries.some
      case List("country", code) => Country.Code.from(code).toOption.map(Route.CountryOf.apply)
      case List("company", slug) => Company.Slug.from(slug).toOption.map(Route.CompanyOf.apply)
      case List("built-with-scala") => Route.BuiltWithScala.some
      case _ => none[Route]
    }
  }

  /** The route of a full address or of a link: the part from `#`. An address with no hash is [[Route.All]]. */
  def fromHref(href: String): Option[Route] = parse(href.dropWhile(_ =!= '#'))
}
