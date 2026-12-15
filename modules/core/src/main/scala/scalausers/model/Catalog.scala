package scalausers.model

import cats.Eq
import cats.data.{EitherNel, NonEmptyList}
import cats.derived.*
import cats.syntax.all.*
import extras.render.syntax.*
import io.circe.{Codec, Decoder, Encoder}

/** All countries and companies of the site. [[Catalog.from]] is the only way to make one, so each catalog
  * follows the rules of [[CatalogError]].
  */
final case class Catalog private (countries: List[Country], companies: List[Company]) derives Eq

object Catalog {

  /** The name of a company for the duplicate check: lower case, with each run of white space as one space. */
  private def nameKey(name: Company.Name): String = name.value.value.toLowerCase.split("\\s+").mkString(" ")

  private def duplicates[A, K](values: List[A])(key: A => K): List[A] =
    values
      .foldLeft((Set.empty[K], List.empty[A])) {
        case ((seen, found), value) =>
          val k = key(value)
          if (seen.contains(k)) (seen, value :: found) else (seen + k, found)
      } match {
      case (_, found) => found.reverse
    }

  /** Checks the rules and gives all errors, not only the first one. */
  def from(countries: List[Country], companies: List[Company]): EitherNel[CatalogError, Catalog] = {
    val codes = countries.map(_.code).toSet

    val duplicateCountries = duplicates(countries)(_.code).map(country => CatalogError.DuplicateCountry(country.code))
    val duplicateCompanies =
      duplicates(companies)(company => nameKey(company.name)).map(company =>
        CatalogError.DuplicateCompany(company.name)
      )
    // A company with the name of an earlier company is a `DuplicateCompany` error already, so it is not in this check.
    val duplicateSlugs     =
      duplicates(companies.distinctBy(company => nameKey(company.name)))(_.slug).map(company =>
        CatalogError.DuplicateSlug(company.name, company.slug)
      )
    val companyErrors      = companies.flatMap { company =>
      val locations = company.locations
      val unknown   = locations
        .map(_.country)
        .distinct
        .filterNot(codes.contains)
        .map(country => CatalogError.UnknownCountry(company.name, country))
      val repeated  =
        duplicates(locations)(_.country).map(location => CatalogError.DuplicateLocation(company.name, location.country))
      val noWork    = Option.when(company.work.isEmpty)(CatalogError.NoScalaWork(company.name)).toList
      val mismatch  = locations.flatMap(location =>
        location
          .work
          .filter(work => work.status =!= Status.ofDate(work.evidence.date))
          .map(work => CatalogError.StatusMismatch(company.name, location.country, work.status, work.evidence.date))
      )
      unknown ++ repeated ++ noWork ++ mismatch
    }
    val used               = companies.flatMap(_.locations.map(_.country)).toSet
    val unusedCountries = countries.map(_.code).distinct.filterNot(used.contains).map(CatalogError.UnusedCountry.apply)

    NonEmptyList
      .fromList(duplicateCountries ++ duplicateCompanies ++ duplicateSlugs ++ companyErrors ++ unusedCountries)
      .toLeft(Catalog(countries, companies))
  }

  /** Decodes the 2 lists and then checks the rules of [[Catalog.from]]. The error has the message of each broken rule. */
  given catalogCodec: Codec[Catalog] =
    Codec.from(
      Decoder
        .forProduct2("countries", "companies")((countries: List[Country], companies: List[Company]) =>
          (countries, companies)
        )
        .emap {
          case (countries, companies) =>
            Catalog.from(countries, companies).leftMap(_.map(CatalogError.message).toList.mkString(" "))
        },
      Encoder.forProduct2("countries", "companies")(catalog => (catalog.countries, catalog.companies)),
    )

  extension (catalog: Catalog) {

    def country(code: Country.Code): Option[Country] = catalog.countries.find(_.code === code)

    def company(slug: Company.Slug): Option[Company] = catalog.companies.find(_.slug === slug)
  }
}

/** A rule of the data file that the data does not follow. */
enum CatalogError derives Eq {

  /** The same country code is in the list of countries more than one time. */
  case DuplicateCountry(country: Country.Code)

  /** A location of a company has a country that is not in the list of countries. */
  case UnknownCountry(company: Company.Name, country: Country.Code)

  /** The same company is in the list of companies more than one time. */
  case DuplicateCompany(company: Company.Name)

  /** A company has the slug of an earlier company with another name. */
  case DuplicateSlug(company: Company.Name, slug: Company.Slug)

  /** A company has 2 locations in the same country. */
  case DuplicateLocation(company: Company.Name, country: Country.Code)

  /** No location of a company has Scala work. */
  case NoScalaWork(company: Company.Name)

  /** The status does not agree with the evidence date (see [[Status.ofDate]]). */
  case StatusMismatch(company: Company.Name, country: Country.Code, status: Status, date: EvidenceDate)

  /** No company has a location in a country of the list. */
  case UnusedCountry(country: Country.Code)
}

object CatalogError {

  def message(error: CatalogError): String = error match {
    case CatalogError.DuplicateCountry(country) =>
      render"The country `$country` is in `countries` more than one time."
    case CatalogError.UnknownCountry(company, country) =>
      render"The company `$company` has the country `$country`, which is not in `countries`."
    case CatalogError.DuplicateCompany(company) =>
      render"The company `$company` is in `companies` more than one time."
    case CatalogError.DuplicateSlug(company, slug) =>
      render"The company `$company` has the slug `$slug`, which an earlier company has."
    case CatalogError.DuplicateLocation(company, country) =>
      render"The company `$company` has more than one location in the country `$country`."
    case CatalogError.NoScalaWork(company) =>
      render"The company `$company` has no location with `use`, `evidence` and `status`."
    case CatalogError.StatusMismatch(company, country, status, date) =>
      s"The company `${company.render}` (`${country.render}`) has the status `${Status.slug(status)}`, but its evidence date " +
        s"${date.render} needs the status `${Status.slug(Status.ofDate(date))}`."
    case CatalogError.UnusedCountry(country) =>
      render"The country `$country` has no company."
  }
}
