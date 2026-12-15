package scalausers

import cats.syntax.all.*
import refined4s.types.all.*
import hedgehog.*
import scalausers.app.{AddMenu, Arrival, DataState, LoadError, Model, Page}
import scalausers.directory.Query
import scalausers.model.*
import scalausers.router.Route
import scalausers.site.Theme

/** Generators and fixed data for the tests of the web app. */
object WebGens {

  val genRoute: Gen[Route] =
    Gen.choice1(
      Gen.constant(Route.All),
      Gen.constant(Route.Continents),
      Gen.constant(Route.Countries),
      Gens.genContinent.map(Route.ContinentOf.apply),
      Gens.genCountryCode.map(Route.CountryOf.apply),
      // The 4 sample companies, and a slug that no company has.
      Gen
        .element1("alpha", "beta", "gamma", "delta", "nobody")
        .map(slug => Route.CompanyOf(Company.Slug.unsafeFrom(slug))),
      Gen.constant(Route.BuiltWithScala),
    )

  val genPage: Gen[Page] =
    Gen.frequency1(
      9 -> genRoute.map(Page.Known.apply),
      1 -> Gen.string(Gen.alpha, Range.linear(1, 8)).map(text => Page.NotFound(s"#/$text/x")),
    )

  val genTheme: Gen[Theme] = Gen.elementUnsafe(Theme.all)

  val genArrival: Gen[Arrival] = Gen.element1(Arrival.FirstPage, Arrival.LaterPage)

  val genAddMenu: Gen[AddMenu] = Gen.element1(AddMenu.Closed, AddMenu.Open)

  val genQuery: Gen[Query] =
    for {
      text     <- Gen.frequency1(3 -> Gen.constant(""), 1 -> Gen.string(Gen.alpha, Range.linear(1, 6)))
      status   <- Gens.genStatus.option
      evidence <- Gens.genEvidenceType.option
    } yield Query(text, status, evidence)

  val genData: Gen[DataState] =
    Gen.frequency1(
      6 -> Gens.genCatalog.map(DataState.Ready.apply),
      1 -> Gen.constant(DataState.Loading),
      1 -> Gen
        .choice1(
          Gen.int(Range.linear(400, 599)).map(LoadError.HttpStatus.apply),
          Gen.string(Gen.alpha, Range.linear(1, 20)).map(LoadError.InvalidData.apply),
          Gen.string(Gen.alpha, Range.linear(1, 20)).map(LoadError.RequestFailed.apply),
        )
        .map(DataState.Failed.apply),
    )

  val genModel: Gen[Model] =
    for {
      page    <- genPage
      arrival <- genArrival
      data    <- genData
      query   <- genQuery
      theme   <- genTheme
      addMenu <- genAddMenu
    } yield Model(page, arrival, data, query, theme, addMenu)

  private def country(code: String, name: String, continent: Continent, latitude: Double, longitude: Double): Country =
    Country(
      Country.Code.unsafeFrom(code),
      Country.Name.unsafeFrom(NonBlankString.unsafeFrom(name)),
      continent,
      GeoPoint(GeoPoint.Latitude.unsafeFrom(latitude), GeoPoint.Longitude.unsafeFrom(longitude)),
    )

  private def company(
    name: String,
    code: String,
    city: String,
    use: String,
    url: String,
    kind: EvidenceType,
    date: EvidenceDate,
  ): Company =
    Company(
      Company.Name.unsafeFrom(NonBlankString.unsafeFrom(name)),
      Gens.slugOf(name),
      Location.Headquarters(
        Country.Code.unsafeFrom(code),
        Company.City.unsafeFrom(NonBlankString.unsafeFrom(city)),
        work(use, url, kind, date).some,
      ),
      Nil,
      none[EvidenceDate],
    )

  def work(use: String, url: String, kind: EvidenceType, date: EvidenceDate): ScalaWork =
    ScalaWork(
      Company.ScalaUse.unsafeFrom(NonBlankString.unsafeFrom(use)),
      Evidence(HttpsUrl.unsafeFrom(Uri.unsafeFrom(url)), kind, date),
      Status.ofDate(date),
      none[Company.City],
    )

  val au: Country.Code = Country.Code("au")
  val jp: Country.Code = Country.Code("jp")
  val pl: Country.Code = Country.Code("pl")

  /** 4 companies in 3 countries on 3 continents. Oceania has the most companies. Europe and Asia have 1 each,
    * so they are in the order of `Continent.all`: Europe and then Asia.
    */
  val sampleCompanies: List[Company] = List(
    company(
      "Alpha",
      "au",
      "Sydney",
      "Payments backend",
      "https://alpha.example.com/blog/scala",
      EvidenceType.EngineeringBlog,
      EvidenceDate.OfYearMonth(EvidenceDate.Year(2024), EvidenceDate.Month(Month(5)))
    ),
    company(
      "Beta",
      "au",
      "Melbourne",
      "Search services",
      "https://github.com/beta/search",
      EvidenceType.OpenSource,
      EvidenceDate.OfYearMonth(EvidenceDate.Year(2018), EvidenceDate.Month(Month(1)))
    ),
    company(
      "Gamma",
      "jp",
      "Tokyo",
      "Ad delivery system",
      "https://conf.example.org/gamma-talk",
      EvidenceType.Talk,
      EvidenceDate.OfYear(EvidenceDate.Year(2023))
    ),
    company(
      "Delta",
      "pl",
      "Kraków",
      "Scala consultancy",
      "https://zio.dev/adopters",
      EvidenceType.AdopterList,
      EvidenceDate.OfYearMonth(EvidenceDate.Year(2026), EvidenceDate.Month(Month(12)))
    ),
  )

  val sampleCountries: List[Country] = List(
    country("au", "Australia", Continent.Oceania, -25.0, 134.0),
    country("jp", "Japan", Continent.Asia, 36.0, 138.0),
    country("pl", "Poland", Continent.Europe, 52.0, 19.5),
  )

  val sampleCatalog: Catalog =
    Catalog.from(sampleCountries, sampleCompanies).fold(errors => sys.error(errors.toList.mkString(", ")), identity)

  /** The sample companies, with 2 offices: Alpha in Japan with no Scala work and no city, and Delta in Australia in
    * Perth with its own Scala work.
    */
  val officeCatalog: Catalog =
    Catalog
      .from(
        sampleCountries,
        sampleCompanies.map { company =>
          company.name.value.value match {
            case "Alpha" =>
              company.copy(offices = List(Location.Office(jp, none[Company.City], none[ScalaWork])))
            case "Delta" =>
              company.copy(offices =
                List(
                  Location.Office(
                    au,
                    Company.City(NonBlankString("Perth")).some,
                    work(
                      "Data pipelines",
                      "https://delta.example.com/jobs/1",
                      EvidenceType.JobAd,
                      EvidenceDate.OfYearMonth(EvidenceDate.Year(2025), EvidenceDate.Month(Month(3))),
                    ).some,
                  )
                )
              )
            case _ => company
          }
        },
      )
      .fold(errors => sys.error(errors.toList.mkString(", ")), identity)

  def sampleModel(route: Route): Model =
    Model(
      Page.Known(route),
      Arrival.LaterPage,
      DataState.Ready(sampleCatalog),
      Query.empty,
      Theme.Light,
      AddMenu.Closed
    )
}
