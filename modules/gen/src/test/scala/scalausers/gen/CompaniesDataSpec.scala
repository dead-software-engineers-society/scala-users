package scalausers.gen

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.syntax.*
import scalausers.directory.Search
import scalausers.model.*

import java.time.YearMonth

/** Checks of the data file of the site, `modules/core/src/main/resources/data/companies.yaml`. */
object CompaniesDataSpec extends Properties {

  override def tests: List[Test] = List(
    example("the data file decodes and follows the rules of the catalog", decodes),
    example("each country code is an ISO 3166-1 alpha-2 code", isoCountryCodes),
    example("each evidence URL uses https", httpsUrls),
    example("each status is an allowed value and agrees with the evidence date", statuses),
    example("no company is in one country two times", noDuplicates),
    example("each company has a country of the list, and each country has a company", countries),
    example("each evidence type is an accepted kind of evidence", evidenceTypes),
    example("no evidence date is in the future", dates),
    example("each text is short, and has no code marks and no full stop at the end", texts),
    example("the point of each country is on land or near it", positions),
    example("the countries and the companies are in the order of the file rules", order),
  )

  private lazy val loaded: Either[GenError, Catalog] = CatalogYaml.fromResource

  private def withCatalog(check: Catalog => Result): Result =
    loaded.fold(error => Result.failure.log(GenError.message(error)), check)

  private def named(company: Company): String = s"${company.name.value.value} (${company.country.value})"

  def decodes: Result =
    withCatalog { catalog =>
      Result.all(
        List(
          Result.assert(catalog.companies.length >= 100).log(s"${catalog.companies.length.toString} companies"),
          Result.assert(catalog.countries.length >= 20).log(s"${catalog.countries.length.toString} countries"),
        )
      )
    }

  def isoCountryCodes: Result =
    withCatalog { catalog =>
      val iso = java.util.Locale.getISOCountries.toList.map(_.toLowerCase).toSet
      Result.all(
        (catalog.countries.map(_.code) ++ catalog.companies.map(_.country))
          .distinct
          .map(code =>
            Result
              .assert(iso.contains(code.value))
              .log(s"[${code.value}] is not an ISO 3166-1 alpha-2 code")
          )
      )
    }

  def httpsUrls: Result =
    withCatalog { catalog =>
      Result.all(
        catalog.companies.map { company =>
          val url = company.evidence.url.value.value
          Result
            .assert(url.startsWith("https://") && java.net.URI.create(url).getHost.nonEmpty)
            .log(s"${named(company)}: $url")
        }
      )
    }

  def statuses: Result =
    withCatalog { catalog =>
      Result.all(
        catalog.companies.map { company =>
          Result
            .assert(Status.all.contains(company.status) && company.status === Status.ofDate(company.evidence.date))
            .log(
              s"${named(company)}: ${Status.slug(company.status)} with ${EvidenceDate.render(company.evidence.date)}"
            )
        }
      )
    }

  def noDuplicates: Result =
    withCatalog { catalog =>
      val repeated = catalog
        .companies
        .groupBy(company => (Search.fold(company.name.value.value), company.country.value))
        .collect { case (key, companies) if companies.length > 1 => key }
        .toList
      repeated ==== Nil
    }

  def countries: Result =
    withCatalog { catalog =>
      val codes = catalog.countries.map(_.code.value)
      Result.all(
        List(
          codes.distinct.length ==== codes.length,
          catalog.companies.map(_.country.value).filterNot(codes.contains).distinct ==== Nil,
          codes.filterNot(catalog.companies.map(_.country.value).contains) ==== Nil,
        )
      )
    }

  def evidenceTypes: Result =
    withCatalog { catalog =>
      Result.assert(catalog.companies.forall(company => EvidenceType.all.contains(company.evidence.kind)))
    }

  def dates: Result =
    withCatalog { catalog =>
      val now = YearMonth.now()
      (EvidenceDate.EvidenceYear.from(now.getYear), now.getMonthValue.refinedNewtype[EvidenceDate.EvidenceMonth])
        .mapN(EvidenceDate.OfMonth.apply) match {
        case Right(today) =>
          Result.all(
            catalog.companies.map { company =>
              Result
                .assert(EvidenceDate.ordering.lteq(company.evidence.date, today))
                .log(s"${named(company)}: ${EvidenceDate.render(company.evidence.date)} is in the future")
            }
          )
        case Left(error) =>
          Result.failure.log(s"Today is not a valid evidence date: $error")
      }
    }

  def texts: Result =
    withCatalog { catalog =>
      Result.all(
        catalog.companies.flatMap { company =>
          val use = company.use.value.value
          List(
            Result
              .assert(use.length <= 100)
              .log(s"${named(company)}: the use text has ${use.length.toString} characters"),
            Result.assert(!use.endsWith(".")).log(s"${named(company)}: the use text ends with a full stop"),
            Result
              .assert(!use.contains("`") && !company.name.value.value.contains("`"))
              .log(s"${named(company)}: code marks"),
            Result
              .assert(use.headOption.exists(c => c.isUpper || c.isDigit))
              .log(s"${named(company)}: the use text must start with a capital letter"),
            Result.assert(company.name.value.value.length <= 40).log(s"${named(company)}: the name is long"),
            Result.assert(company.city.value.value.length <= 40).log(s"${named(company)}: the city is long"),
          )
        }
      )
    }

  def positions: Result =
    withCatalog { catalog =>
      import scalausers.worldmap.WorldLand
      // A small country can be between 2 dots of the land grid, so a dot within one step also counts.
      def nearLand(latitude: Double, longitude: Double): Boolean =
        (for {
          dLat <- List(-WorldLand.Step, 0.0, WorldLand.Step)
          dLon <- List(-WorldLand.Step, 0.0, WorldLand.Step)
        } yield WorldLand.isLand(latitude + dLat, longitude + dLon)).exists(identity)
      Result.all(
        catalog.countries.map { country =>
          Result
            .assert(nearLand(country.position.latitude.value, country.position.longitude.value))
            .log(s"${country.name.value.value}: the point is in the sea")
        }
      )
    }

  def order: Result =
    withCatalog { catalog =>
      val countryCodes = catalog.countries.map(_.code.value)
      val nameOf       = catalog.countries.map(country => country.code.value -> country.name.value.value).toMap
      val keys         =
        catalog
          .companies
          .map(company => (nameOf.getOrElse(company.country.value, ""), company.name.value.value.toLowerCase))
      Result.all(
        List(
          (countryCodes ==== countryCodes.sorted).log("The countries must be in the order of their codes"),
          (keys ==== keys.sorted)
            .log("The companies must be in the order of their country names, and then of their names"),
        )
      )
    }
}
