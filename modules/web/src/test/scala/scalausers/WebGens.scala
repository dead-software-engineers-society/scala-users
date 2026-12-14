package scalausers

import refined4s.types.all.*
import hedgehog.*
import scalausers.app.{Arrival, DataState, LoadError, Model, Page}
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
      Gen.constant(Route.BuiltWithScala),
    )

  val genPage: Gen[Page] =
    Gen.frequency1(
      9 -> genRoute.map(Page.Known.apply),
      1 -> Gen.string(Gen.alpha, Range.linear(1, 8)).map(text => Page.NotFound(s"#/$text/x")),
    )

  val genTheme: Gen[Theme] = Gen.elementUnsafe(Theme.all)

  val genArrival: Gen[Arrival] = Gen.element1(Arrival.FirstPage, Arrival.LaterPage)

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
    } yield Model(page, arrival, data, query, theme)

  private def country(code: String, name: String, continent: Continent, latitude: Double, longitude: Double): Country =
    Country(
      CountryCode.unsafeFrom(code),
      CountryName.unsafeFrom(NonBlankString.unsafeFrom(name)),
      continent,
      GeoPoint(Latitude.unsafeFrom(latitude), Longitude.unsafeFrom(longitude)),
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
      CompanyName.unsafeFrom(NonBlankString.unsafeFrom(name)),
      CountryCode.unsafeFrom(code),
      City.unsafeFrom(NonBlankString.unsafeFrom(city)),
      ScalaUse.unsafeFrom(NonBlankString.unsafeFrom(use)),
      Evidence(HttpsUrl.unsafeFrom(Uri.unsafeFrom(url)), kind, date),
      Status.ofDate(date),
    )

  val au: CountryCode = CountryCode.unsafeFrom("au")
  val jp: CountryCode = CountryCode.unsafeFrom("jp")
  val pl: CountryCode = CountryCode.unsafeFrom("pl")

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
      EvidenceDate.OfMonth(EvidenceDate.EvidenceYear.unsafeFrom(2024), EvidenceDate.EvidenceMonth(Month(5)))
    ),
    company(
      "Beta",
      "au",
      "Melbourne",
      "Search services",
      "https://github.com/beta/search",
      EvidenceType.OpenSource,
      EvidenceDate.OfMonth(EvidenceDate.EvidenceYear.unsafeFrom(2018), EvidenceDate.EvidenceMonth(Month(1)))
    ),
    company(
      "Gamma",
      "jp",
      "Tokyo",
      "Ad delivery system",
      "https://conf.example.org/gamma-talk",
      EvidenceType.Talk,
      EvidenceDate.OfYear(EvidenceDate.EvidenceYear.unsafeFrom(2023))
    ),
    company(
      "Delta",
      "pl",
      "Kraków",
      "Scala consultancy",
      "https://zio.dev/adopters",
      EvidenceType.AdopterList,
      EvidenceDate.OfMonth(EvidenceDate.EvidenceYear.unsafeFrom(2026), EvidenceDate.EvidenceMonth(Month(12)))
    ),
  )

  val sampleCatalog: Catalog =
    Catalog
      .from(
        List(
          country("au", "Australia", Continent.Oceania, -25.0, 134.0),
          country("jp", "Japan", Continent.Asia, 36.0, 138.0),
          country("pl", "Poland", Continent.Europe, 52.0, 19.5),
        ),
        sampleCompanies,
      )
      .fold(errors => sys.error(errors.toList.mkString(", ")), identity)

  def sampleModel(route: Route): Model =
    Model(Page.Known(route), Arrival.LaterPage, DataState.Ready(sampleCatalog), Query.empty, Theme.Light)
}
