package scalausers.router

import hedgehog.*
import hedgehog.runner.*
import scalausers.Gens
import scalausers.model.{Company, Continent, Country}

object RouteSpec extends Properties {

  override def tests: List[Test] = List(
    property("parse(render(route)) gives the route back", roundTrip),
    example("each view has its own hash", renderExamples),
    example("an empty hash is the page of all companies", emptyHash),
    example(
      "a hash parses with or without the slash at the end, and a country code or a slug in upper case parses",
      lenient
    ),
    example("an unknown hash does not parse", invalid),
    property("fromHref reads the hash of a full address", fromHref),
    example("an address with no hash is the page of all companies", fromHrefNoHash),
  )

  val genRoute: Gen[Route] =
    Gen.choice1(
      Gen.constant(Route.All),
      Gen.constant(Route.Continents),
      Gen.constant(Route.Countries),
      Gens.genContinent.map(Route.ContinentOf.apply),
      Gens.genCountryCode.map(Route.CountryOf.apply),
      Gens.genSlug.map(Route.CompanyOf.apply),
      Gen.constant(Route.BuiltWithScala),
    )

  def roundTrip: Property =
    for {
      route <- genRoute.log("route")
    } yield Route.parse(Route.render(route)) ==== Some(route)

  def renderExamples: Result =
    Result.all(
      List(
        Route.render(Route.All) ==== "#/",
        Route.render(Route.Continents) ==== "#/continents",
        Route.render(Route.ContinentOf(Continent.NorthAmerica)) ==== "#/continent/north-america",
        Route.render(Route.Countries) ==== "#/countries",
        Route.render(Route.CountryOf(Country.Code("au"))) ==== "#/country/au",
        Route.render(Route.CompanyOf(Company.Slug("x-twitter"))) ==== "#/company/x-twitter",
        Route.render(Route.BuiltWithScala) ==== "#/built-with-scala",
      )
    )

  def emptyHash: Result =
    Result.all(List("", "#", "#/").map(hash => Route.parse(hash) ==== Some(Route.All)))

  def lenient: Result =
    Result.all(
      List(
        Route.parse("#/countries/") ==== Some(Route.Countries),
        Route.parse("#countries") ==== Some(Route.Countries),
        Route.parse("#/country/AU") ==== Some(Route.CountryOf(Country.Code("au"))),
        Route.parse("#/continent/Europe") ==== Some(Route.ContinentOf(Continent.Europe)),
        Route.parse("#/Built-With-Scala/") ==== Some(Route.BuiltWithScala),
        Route.parse("#/company/X-Twitter/") ==== Some(Route.CompanyOf(Company.Slug("x-twitter"))),
      )
    )

  def invalid: Result =
    Result.all(
      List(
        "#/country",
        "#/country/",
        "#/country/aus",
        "#/country/a1",
        "#/country/au/sydney",
        "#/continent",
        "#/continent/antarctica",
        "#/continents/europe",
        "#/about",
        "#/all",
        "#/built-with",
        "#/built-with-scala/x",
        "#/company",
        "#/company/",
        "#/company/x--twitter",
        "#/company/-x",
        "#/company/x_twitter",
        "#/company/x/twitter",
        "#/companies/x",
      ).map(hash => (Route.parse(hash) ==== None).log(hash))
    )

  def fromHref: Property =
    for {
      route <- genRoute.log("route")
      base  <- Gen.element1("", "/", "https://scala-users.dses.io/", "http://localhost:5173/index.html").log("base")
    } yield Route.fromHref(base + Route.render(route)) ==== Some(route)

  def fromHrefNoHash: Result =
    Result.all(
      List("", "/", "https://scala-users.dses.io/", "http://localhost:5173/index.html").map(href =>
        Route.fromHref(href) ==== Some(Route.All)
      )
    )
}
