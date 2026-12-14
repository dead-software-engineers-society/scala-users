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
    val unknownCountries   = companies
      .filterNot(company => codes.contains(company.country))
      .map(company => CatalogError.UnknownCountry(company.name, company.country))
    val duplicateCompanies = duplicates(companies)(company => (nameKey(company.name), company.country))
      .map(company => CatalogError.DuplicateCompany(company.name, company.country))
    val statusMismatches   = companies
      .filter(company => company.status =!= Status.ofDate(company.evidence.date))
      .map(company => CatalogError.StatusMismatch(company.name, company.country, company.status, company.evidence.date))
    val used               = companies.map(_.country).toSet
    val unusedCountries = countries.map(_.code).distinct.filterNot(used.contains).map(CatalogError.UnusedCountry.apply)

    NonEmptyList
      .fromList(duplicateCountries ++ unknownCountries ++ duplicateCompanies ++ statusMismatches ++ unusedCountries)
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
  }
}

/** A rule of the data file that the data does not follow. */
enum CatalogError derives Eq {

  /** The same country code is in the list of countries more than one time. */
  case DuplicateCountry(country: Country.Code)

  /** A company has a country that is not in the list of countries. */
  case UnknownCountry(company: Company.Name, country: Country.Code)

  /** The same company is in one country more than one time. */
  case DuplicateCompany(company: Company.Name, country: Country.Code)

  /** The status does not agree with the evidence date (see [[Status.ofDate]]). */
  case StatusMismatch(company: Company.Name, country: Country.Code, status: Status, date: EvidenceDate)

  /** A country of the list has no company. */
  case UnusedCountry(country: Country.Code)
}

object CatalogError {

  def message(error: CatalogError): String = error match {
    case CatalogError.DuplicateCountry(country) =>
      s"The country `${country.render}` is in `countries` more than one time."
    case CatalogError.UnknownCountry(company, country) =>
      s"The company `${company.render}` has the country `${country.render}`, which is not in `countries`."
    case CatalogError.DuplicateCompany(company, country) =>
      s"The company `${company.render}` is in the country `${country.render}` more than one time."
    case CatalogError.StatusMismatch(company, country, status, date) =>
      s"The company `${company.render}` (`${country.render}`) has the status `${Status.slug(status)}`, but its evidence date " +
        s"${EvidenceDate.render(date)} needs the status `${Status.slug(Status.ofDate(date))}`."
    case CatalogError.UnusedCountry(country) =>
      s"The country `${country.render}` has no company."
  }
}
