package scalausers.gen

import cats.syntax.all.*
import extras.render.syntax.*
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
    example("the ISO 3166-1 alpha-2 codes of the model are the codes of the JDK", isoCountryCodes),
    example("each evidence URL uses https", httpsUrls),
    example("each status is an allowed value and agrees with the evidence date", statuses),
    example("no company is in the data two times, and no company has 2 locations in one country", noDuplicates),
    example("each location has a country of the list, and each country has a location", countries),
    example("each company has Scala work in at least one location", scalaWork),
    example("a closed date is not in the future, and a team city is not the city of its location", closedAndTeamCity),
    example("each evidence type is an accepted kind of evidence", evidenceTypes),
    example("no evidence date is in the future", dates),
    example("each text is short, and has no code marks and no full stop at the end", texts),
    example("the point of each country is on land or near it", positions),
    example("the countries and the companies are in the order of the file rules", order),
    example("the offices of each company are in the order of their country codes", officeOrder),
  )

  private lazy val loaded: Either[GenError, Catalog] = CatalogYaml.fromResource

  private def withCatalog(check: Catalog => Result): Result =
    loaded.fold(error => Result.failure.log(GenError.message(error)), check)

  private def named(company: Company, location: Location): String =
    s"${company.name.value.value} (${location.country.value})"

  /** Each Scala work of the data, with the name of its company and its country. */
  private def works(catalog: Catalog): List[(String, ScalaWork)] =
    catalog
      .companies
      .flatMap(company => company.locations.flatMap(location => location.work.map(named(company, location) -> _)))

  def decodes: Result =
    withCatalog { catalog =>
      Result.all(
        List(
          Result.assert(catalog.companies.length >= 100).log(s"${catalog.companies.length.toString} companies"),
          Result.assert(catalog.countries.length >= 20).log(s"${catalog.countries.length.toString} countries"),
        )
      )
    }

  /** `Country.Code` accepts only the codes in `IsoCountryCodes.All`, so the data file cannot have another code. If a
    * new JDK adds or removes a code, this test fails: then update `IsoCountryCodes.All`.
    */
  def isoCountryCodes: Result = {
    val jdk = java.util.Locale.getISOCountries.toList.map(_.toLowerCase).toSet
    Result.all(
      List(
        Result
          .assert((IsoCountryCodes.All -- jdk).isEmpty)
          .log(s"Not in the JDK: ${(IsoCountryCodes.All -- jdk).toList.sorted.mkString(", ")}"),
        Result
          .assert((jdk -- IsoCountryCodes.All).isEmpty)
          .log(s"Not in IsoCountryCodes.All: ${(jdk -- IsoCountryCodes.All).toList.sorted.mkString(", ")}"),
      )
    )
  }

  def httpsUrls: Result =
    withCatalog { catalog =>
      Result.all(
        works(catalog).map {
          case (name, work) =>
            val url = work.evidence.url.value.value
            Result
              .assert(url.startsWith("https://") && java.net.URI.create(url).getHost.nonEmpty)
              .log(s"$name: $url")
        }
      )
    }

  def statuses: Result =
    withCatalog { catalog =>
      Result.all(
        works(catalog).map {
          case (name, work) =>
            Result
              .assert(Status.all.contains(work.status) && work.status === Status.ofDate(work.evidence.date))
              .log(s"$name: ${Status.slug(work.status)} with ${work.evidence.date.render}")
        }
      )
    }

  def noDuplicates: Result =
    withCatalog { catalog =>
      val repeated  = catalog
        .companies
        .groupBy(company => Search.fold(company.name.value.value))
        .collect { case (key, companies) if companies.length > 1 => key }
        .toList
      val locations = catalog.companies.flatMap { company =>
        val codes = company.locations.map(_.country.value)
        codes.diff(codes.distinct).map(code => s"${company.name.value.value} ($code)")
      }
      Result.all(List(repeated ==== Nil, locations ==== Nil))
    }

  def countries: Result =
    withCatalog { catalog =>
      val codes = catalog.countries.map(_.code.value)
      val used  = catalog.companies.flatMap(_.locations.map(_.country.value))
      Result.all(
        List(
          codes.distinct.length ==== codes.length,
          used.filterNot(codes.contains).distinct ==== Nil,
          codes.filterNot(used.contains) ==== Nil,
        )
      )
    }

  def scalaWork: Result =
    withCatalog { catalog =>
      catalog.companies.filter(_.work.isEmpty).map(_.name.value.value) ==== Nil
    }

  def evidenceTypes: Result =
    withCatalog { catalog =>
      Result.assert(works(catalog).forall { case (_, work) => EvidenceType.all.contains(work.evidence.kind) })
    }

  def dates: Result =
    withCatalog { catalog =>
      val now = YearMonth.now()
      (EvidenceDate.Year.from(now.getYear), now.getMonthValue.refinedNewtype[EvidenceDate.Month])
        .mapN(EvidenceDate.OfYearMonth.apply) match {
        case Right(today) =>
          Result.all(
            works(catalog).map {
              case (name, work) =>
                Result
                  .assert(EvidenceDate.ordering.lteq(work.evidence.date, today))
                  .log(s"$name: ${work.evidence.date.render} is in the future")
            }
          )
        case Left(error) =>
          Result.failure.log(s"Today is not a valid evidence date: $error")
      }
    }

  def texts: Result =
    withCatalog { catalog =>
      val uses   = works(catalog).flatMap {
        case (name, work) =>
          val use = work.use.value.value
          List(
            Result.assert(use.length <= 100).log(s"$name: the use text has ${use.length.toString} characters"),
            Result.assert(!use.endsWith(".")).log(s"$name: the use text ends with a full stop"),
            Result.assert(!use.contains("`")).log(s"$name: code marks in the use text"),
            Result
              .assert(use.headOption.exists(c => c.isUpper || c.isDigit))
              .log(s"$name: the use text must start with a capital letter"),
          )
      }
      val names  = catalog.companies.flatMap { company =>
        val name = company.name.value.value
        List(
          Result.assert(!name.contains("`")).log(s"$name: code marks in the name"),
          Result.assert(name.length <= 40).log(s"$name: the name is long"),
        )
      }
      val cities = catalog
        .companies
        .flatMap(company =>
          company
            .locations
            .flatMap(location =>
              location
                .city
                .map(city =>
                  Result.assert(city.value.value.length <= 40).log(s"${named(company, location)}: the city is long")
                )
            )
        )
      Result.all(uses ++ names ++ cities)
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
      val names        = catalog.companies.map(company => Search.fold(company.name.value.value))
      Result.all(
        List(
          (countryCodes ==== countryCodes.sorted).log("The countries must be in the order of their codes"),
          (names ==== names.sorted).log("The companies must be in the order of their names"),
        )
      )
    }

  def officeOrder: Result =
    withCatalog { catalog =>
      Result.all(catalog.companies.map { company =>
        val codes = company.offices.map(_.country.value)
        (codes ==== codes.sorted).log(s"${company.name.value.value}: the offices must be in the order of their codes")
      })
    }

  def closedAndTeamCity: Result =
    withCatalog { catalog =>
      val now    = YearMonth.now()
      val closed = catalog
        .companies
        .flatMap(company =>
          company
            .closed
            .map(date =>
              Result
                .assert(EvidenceDate.year(date).value <= now.getYear)
                .log(s"${company.name.value.value}: closed in ${date.render}, in the future")
            )
        )
      val cities = catalog
        .companies
        .flatMap(company =>
          company
            .locations
            .flatMap(location =>
              location
                .work
                .flatMap(_.city)
                .map(team =>
                  Result
                    .assert(
                      !location.city.exists(city => Search.fold(city.value.value) === Search.fold(team.value.value))
                    )
                    .log(s"${named(company, location)}: the team city is the city of the location")
                )
            )
        )
      Result.all(closed ++ cities)
    }
}
