package scalausers.view

import cats.syntax.all.*
import scalausers.app.{DataState, Model, Msg, Page}
import scalausers.directory.{ContinentCount, Directory, Query}
import scalausers.model.*
import scalausers.router.Route
import scalausers.site.Site
import tyrian.*
import tyrian.Html.*

/** The content of each page, between the header and the footer. */
object PageView {

  /** The heading of the page. It can get the focus, so that a screen reader reads it after a move to the page. */
  private def pageTitle(children: List[Elem[Msg]]): Html[Msg] =
    h1(id := Ids.PageTitle, tabIndex := -1)(children)

  private def crumbs(routes: List[(String, Route)]): Html[Msg] =
    nav(cls := "crumbs", attribute("aria-label", "Breadcrumb"))(
      routes.flatMap {
        case (name, route) => List[Elem[Msg]](a(href := Route.render(route))(text(name)), Icons.chevron(14))
      }
    )

  private def all(catalog: Catalog, places: List[ContinentCount], query: Query): List[Html[Msg]] =
    List(
      section(cls := "hero")(
        div(
          pageTitle(List(text("Who uses Scala, and where"))),
          p(cls := "lede")(text(Site.description(catalog.companies.length, catalog.countries.length))),
          FiltersView.search(query, FiltersView.SearchSize.Large),
          a(cls := "more", href := Route.render(Route.Countries))(text("Browse by country"), Icons.chevron(16)),
        ),
        MapView.plate(places, none[Continent]),
      ),
      section(
        h2(cls := "sec")(text("Index of places")),
        PlacesView.index(places, PlacesView.HeadingLevel.Three),
      ),
    )

  private def continents(catalog: Catalog, places: List[ContinentCount]): List[Html[Msg]] =
    List(
      section(cls := "head split")(
        div(
          pageTitle(List(text("Continents"))),
          p(cls := "lede")(
            text(
              s"${Ui.counted(places.length, "continent", "continents")}, ${Ui.companies(catalog.companies.length)}. " +
                "Select a continent on the map or in the list of companies."
            )
          ),
        ),
        MapView.plate(places, none[Continent]),
      )
    )

  private def continentOf(continent: Continent, places: List[ContinentCount]): List[Html[Msg]] = {
    val place = places.find(_.continent === continent)
    val lede  = place.fold("The data has no company on this continent yet")(found =>
      s"${Ui.companies(found.count)} in ${Ui.countries(found.countries.length)}"
    )
    List(
      section(cls := "head split")(
        div(
          List[Elem[Msg]](
            crumbs(List("Continents" -> Route.Continents)),
            pageTitle(List(text(Continent.name(continent)))),
            p(cls := "lede")(text(lede)),
          ) ++ place.map(PlacesView.countriesOf).toList
        ),
        MapView.plate(places, continent.some),
      )
    )
  }

  private def countries(catalog: Catalog, places: List[ContinentCount]): List[Html[Msg]] =
    List(
      section(cls := "head")(
        pageTitle(List(text("Countries"))),
        p(cls := "lede")(text(s"${Ui.countries(catalog.countries.length)}, in groups by continent")),
      ),
      PlacesView.index(places, PlacesView.HeadingLevel.Two),
    )

  private def countryOf(country: Country, count: Int): List[Html[Msg]] =
    List(
      section(cls := "head")(
        crumbs(
          List(
            "Continents"                      -> Route.Continents,
            Continent.name(country.continent) -> Route.ContinentOf(country.continent)
          )
        ),
        pageTitle(List(Ui.flag(country.code), text(country.name.value))),
        p(cls := "lede")(text(s"${Ui.companies(count)} with public evidence of Scala work in ${country.name.value}")),
      )
    )

  private def message(heading: String, body: String, link: (String, Route)): List[Html[Msg]] = {
    val (name, route) = link
    List(
      section(cls := "head message")(
        pageTitle(List(text(heading))),
        p(cls := "lede")(text(body)),
        a(cls := "more", href := Route.render(route))(text(name), Icons.chevron(16)),
      )
    )
  }

  private def empty: Html[Msg] =
    div(cls := "empty")(
      p(text("No company matches the search and the filters")),
      button(tpe := "button", cls := "clear", onClick(Msg.FiltersCleared))(text("Remove the search and the filters")),
    )

  /** The filter bar and the companies of a route. */
  private def companies(catalog: Catalog, route: Route, query: Query): List[Html[Msg]] = {
    val listing   = Directory.listing(catalog, route, query)
    val shown     = Directory.size(listing)
    val total     = Directory.inScope(catalog, route).length
    val searchBox = route match {
      // The page of all companies has the search box in its heading.
      case Route.All => none[FiltersView.SearchSize]
      case Route.Continents | Route.Countries | Route.ContinentOf(_) | Route.CountryOf(_) =>
        FiltersView.SearchSize.Small.some
    }
    List[Html[Msg]](
      h2(cls := "vh")(text("Companies")),
      FiltersView.bar(query, shown, total, searchBox),
    ) ++ (if (shown === 0) List(empty) else CardsView.listing(catalog, listing))
  }

  def ready(catalog: Catalog, page: Page, query: Query): List[Html[Msg]] = {
    val places = Directory.places(catalog)
    page match {
      case Page.Known(Route.All) =>
        all(catalog, places, query) ++ companies(catalog, Route.All, query)
      case Page.Known(Route.Continents) =>
        continents(catalog, places) ++ companies(catalog, Route.Continents, query)
      case Page.Known(route @ Route.ContinentOf(continent)) =>
        continentOf(continent, places) ++
          (if (places.exists(_.continent === continent)) companies(catalog, route, query) else Nil)
      case Page.Known(Route.Countries) =>
        countries(catalog, places) ++ companies(catalog, Route.Countries, query)
      case Page.Known(route @ Route.CountryOf(code)) =>
        catalog.country(code) match {
          case Some(country) =>
            countryOf(country, Directory.inScope(catalog, route).length) ++ companies(catalog, route, query)
          case None =>
            message(
              "No companies for this country",
              s"The data has no company in a country with the code ${code.value.toUpperCase}.",
              "All countries" -> Route.Countries,
            )
        }
      case Page.NotFound(address) =>
        message("Page not found", s"The site has no page with the address $address.", "All companies" -> Route.All)
    }
  }

  def loading: List[Html[Msg]] =
    List(
      section(cls := "head message")(
        pageTitle(List(text(Site.Title))),
        p(cls := "lede", role := "status")(text("Loading the companies")),
      )
    )

  def failed(reason: String): List[Html[Msg]] =
    List(
      section(cls := "head message", role := "alert")(
        pageTitle(List(text("The companies did not load"))),
        p(cls := "lede")(
          text("Load the page again. If the problem continues, the list of all companies is on GitHub.")
        ),
        p(cls := "reason")(text(reason)),
        Ui.externalLink(
          "more",
          Site.DataFileUrl,
          List(text("The data file on GitHub"), Icons.external(14)),
          "the data file"
        ),
      )
    )

  def content(model: Model): List[Html[Msg]] = model.data match {
    case DataState.Loading => loading
    case DataState.Failed(reason) => failed(reason)
    case DataState.Ready(catalog) => ready(catalog, model.page, model.query)
  }
}
