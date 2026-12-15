package scalausers.view

import cats.syntax.all.*
import extras.render.syntax.*
import scalausers.app.{DataState, LoadError, Model, Msg, Page}
import scalausers.directory.{ContinentCount, Directory, OfficeGroup, OfficePlace, Query}
import scalausers.model.*
import scalausers.router.Route
import scalausers.site.Site
import tyrian.*
import tyrian.Html.*

/** The content of each page, between the header and the footer. */
object PageView {

  /** The heading of the page. It can get the focus, so that a screen reader reads it after a move to the page. */
  private[view] def pageTitle(children: List[Elem[Msg]]): Html[Msg] =
    h1(id := Ids.PageTitle, tabIndex := -1)(children)

  private def crumbs(routes: List[(String, Route)]): Html[Msg] =
    nav(cls := "crumbs", attribute("aria-label", "Breadcrumb"))(
      routes.flatMap {
        case (name, route) => List[Elem[Msg]](a(href := Route.render(route))(text(name)), Icons.chevron(14))
      }
    )

  /** The number of matching companies of each country that has a match. `None` means no search and no filter. */
  private type Matches = Option[Map[Country.Code, Int]]

  /** While the search box has text, the page is in results mode: the index of places does not show, so that the
    * companies start under the heading, and the number of matches shows at the search box.
    */
  private def all(catalog: Catalog, places: List[ContinentCount], query: Query, matches: Matches): List[Html[Msg]] = {
    val total                    = catalog.companies.length
    val searching                = Query.hasText(query)
    // The count in the filter bar is the one that a screen reader says, so this one is plain text.
    val count: Option[Html[Msg]] = Option.when(searching)(
      p(cls := "search-count")(text(FiltersView.countText(query, matches.fold(total)(_.values.sum), total)))
    )
    val heading: List[Elem[Msg]] = List[Elem[Msg]](
      pageTitle(List(text("Who uses Scala, and where"))),
      p(cls := "lede")(text(Site.description(total, catalog.countries.length))),
      FiltersView.search(query, FiltersView.SearchSize.Large),
    ) ++ count.toList ++ List[Elem[Msg]](
      a(cls := "more", href := Route.render(Route.Countries))(text("Browse by country"), Icons.chevron(16))
    )
    val hero: Html[Msg]          = section(cls := (if (searching) "hero searching" else "hero"))(
      div(heading),
      MapView.plate(places, none[Continent], matches),
    )
    val index: Option[Html[Msg]] = Option.when(!searching)(
      section(
        h2(cls := "sec")(text("Index of places")),
        PlacesView.index(places, PlacesView.HeadingLevel.Three),
      )
    )
    hero :: index.toList
  }

  private def continents(catalog: Catalog, places: List[ContinentCount], matches: Matches): List[Html[Msg]] =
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
        MapView.plate(places, none[Continent], matches),
      )
    )

  private def continentOf(continent: Continent, places: List[ContinentCount], matches: Matches): List[Html[Msg]] = {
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
        MapView.plate(places, continent.some, matches),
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
        pageTitle(List(Ui.flag(country.code), text(country.name.render))),
        p(cls := "lede")(
          text(
            s"${Ui.companies(count)} with public evidence of Scala work, and with the headquarters or an office in " +
              country.name.render
          )
        ),
      )
    )

  /** "Headquarters in Singapore, Singapore, and offices in 23 other countries". */
  def companyLede(catalog: Catalog, company: Company): String = {
    val headquarters = company.headquarters
    val country = catalog.country(headquarters.country).fold(headquarters.country.render.toUpperCase)(_.name.render)
    val place   = s"Headquarters in ${headquarters.city.render}, $country"
    company.offices.length match {
      case 0 => place
      case 1 => s"$place, and an office in 1 other country"
      case count => s"$place, and offices in ${count.toString} other countries"
    }
  }

  private def officePlace(place: OfficePlace): Html[Msg] =
    li(
      a(href := Route.render(Route.CountryOf(place.country.code)))(
        Ui.flag(place.country.code),
        text((place.city.map(_.render).toList :+ place.country.name.render).mkString(", ")),
      )
    )

  private def officeGroup(group: OfficeGroup): Html[Msg] =
    div(cls := "office-group")(
      h3(text(Continent.name(group.continent))),
      ul(cls := "office-list")(group.offices.map(officePlace)),
    )

  /** The page of one company: the head with the map, the cards of the headquarters and of each office with Scala work,
    * then the other offices as links to their countries. The page has no search box and no filters.
    */
  private def companyOf(catalog: Catalog, places: List[ContinentCount], company: Company): List[Html[Msg]] = {
    val headquarters = catalog.country(company.headquarters.country)
    val crumbsTo     = ("Continents" -> Route.Continents) :: headquarters
      .toList
      .flatMap(country =>
        List(
          Continent.name(country.continent) -> Route.ContinentOf(country.continent),
          country.name.render               -> Route.CountryOf(country.code),
        )
      )
    val others       = Directory.otherOffices(catalog, company)
    val otherCount   = others.map(_.offices.length).sum
    val head         = section(cls := "head split")(
      div(
        crumbs(crumbsTo),
        pageTitle(List(text(company.name.render))),
        p(cls := "lede")(text(companyLede(catalog, company))),
      ),
      MapView.companyPlate(places, company, Directory.countriesOf(company)),
    )
    val cards        = section(cls := "group")(
      h2(cls := "sec")(text("Headquarters and Scala work")),
      ul(cls := "cards")(
        Directory
          .workCards(catalog, company)
          .map(CardsView.card(catalog, CardsView.NameLevel.Three, CardsView.CardPlace.OnCompanyPage))
      ),
    )
    val offices      = Option.when(others.nonEmpty)(
      section(cls := "group offices-of")(
        h2(cls := "sec")(text(s"Other offices, ${Ui.countries(otherCount)}")) :: others.map(officeGroup)
      )
    )
    List(head, cards) ++ offices.toList
  }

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
      case Route.CompanyOf(_) | Route.BuiltWithScala => none[FiltersView.SearchSize]
    }
    List[Html[Msg]](
      h2(cls := "vh")(text("Companies")),
      FiltersView.bar(query, shown, total, searchBox),
    ) ++ (if (shown === 0) List(empty) else CardsView.listing(catalog, listing))
  }

  def ready(catalog: Catalog, page: Page, query: Query): List[Html[Msg]] = {
    val places           = Directory.places(catalog)
    val matches: Matches = Option.when(!Query.isEmpty(query))(Directory.matchCounts(catalog, query))
    page match {
      case Page.Known(Route.All) =>
        all(catalog, places, query, matches) ++ companies(catalog, Route.All, query)
      case Page.Known(Route.Continents) =>
        continents(catalog, places, matches) ++ companies(catalog, Route.Continents, query)
      case Page.Known(route @ Route.ContinentOf(continent)) =>
        continentOf(continent, places, matches) ++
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
              s"The data has no company in a country with the code ${code.render.toUpperCase}.",
              "All countries" -> Route.Countries,
            )
        }
      case Page.Known(Route.CompanyOf(slug)) =>
        catalog.company(slug) match {
          case Some(company) =>
            companyOf(catalog, places, company)
          case None =>
            message(
              "No company with this address",
              s"The data has no company with the address ${slug.render}.",
              "All companies" -> Route.All,
            )
        }
      case Page.Known(Route.BuiltWithScala) => BuiltWithView.page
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

  def content(model: Model): List[Html[Msg]] = model.page match {
    // The page about the site needs no company data.
    case Page.Known(Route.BuiltWithScala) => BuiltWithView.page
    // Each route is named, so that the compiler asks about a new route: does its page need the data?
    case Page.Known(
          Route.All | Route.Continents | Route.Countries | Route.ContinentOf(_) | Route.CountryOf(_) |
          Route.CompanyOf(_)
        ) | Page.NotFound(_) =>
      model.data match {
        case DataState.Loading => loading
        case DataState.Failed(error) => failed(LoadError.message(error))
        case DataState.Ready(catalog) => ready(catalog, model.page, model.query)
      }
  }
}
