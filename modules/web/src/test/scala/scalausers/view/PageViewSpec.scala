package scalausers.view

import refined4s.types.all.*
import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import scalausers.{Gens, WebGens}
import scalausers.app.{Arrival, DataState, LoadError, Model, Msg, Page}
import scalausers.directory.Query
import scalausers.model.*
import scalausers.router.Route
import scalausers.site.{Site, TechStack, Theme}
import tyrian.{render, Tag}

object PageViewSpec extends Properties {

  override def tests: List[Test] = List(
    example("the page of all companies has the heading, the counts, the search box, the map and the index", allPage),
    property("the page of all companies has one card for each company", allCards),
    example(
      "a card has the name, the city, the country, the use, the evidence with its type and date, and the status",
      card
    ),
    example("a country page has each company with its headquarters or an office in the country", officeCountryPage),
    example(
      "a card in an office links the country of the headquarters, and a card in the headquarters does not",
      headquartersLink
    ),
    example(
      "a card in an office with no Scala work shows the work of the headquarters and its country",
      workFromHeadquarters
    ),
    example("a card in an office with its own Scala work shows that work, with no other country", ownOfficeWork),
    example("a card of a closed company has the status Closed in each location", closedCard),
    example("a card names the city of the Scala team when it is not the city of the location", teamCityCard),
    example("the map has one marker for each country, with its name and count, as a link to the country", mapMarkers),
    example("the map is one land path and the markers, with a label for screen readers", mapShape),
    example("the index of places has each continent and each country with its count", index),
    example("the continents page has one group for each continent", continentsPage),
    example(
      "a continent page shows its countries, its companies, and grey markers for the other continents",
      continentPage
    ),
    example("a continent with no company says so, and has no filters", emptyContinent),
    example("the countries page has the index and one group for each country", countriesPage),
    example("a country page has the flag, the name, the count and only the companies of the country", countryPage),
    example("a country that is not in the data, and an unknown address, give a message with a link", notFound),
    example("the status buttons show the chosen status, and a click chooses a status", statusButtons),
    example("the evidence list has each kind of evidence, with the chosen one selected", evidenceSelect),
    example("the search text and the filters reduce the cards, and the count says how many of the total", filtered),
    example(
      "when no company matches, the page says so and has a button that removes the search and the filters",
      noMatch
    ),
    example("only the page of all companies has the large search box, and each page has one search box", searchBoxes),
    property("text in the search box sends the text", searchInput),
    example("a choice in the evidence list sends the kind of evidence, and the first choice sends all", evidenceChange),
    property("the heading levels do not skip a level", headingLevels),
    example(
      "with text in the search box, the page of all companies hides the index and shows the count at the search box",
      resultsMode
    ),
    example(
      "with no text in the search box, the page of all companies keeps the index, also with a filter",
      noResultsMode
    ),
    example(
      "the map keeps a red marker only for a country with a match, and each marker says its matches",
      mapFollowsQuery
    ),
    example(
      "on a continent page, a marker is red only when the country is on the continent and has a match",
      mapOnContinentWithQuery
    ),
    example(
      "the page about the site says that this site is built with Scala, also while the data loads or failed",
      builtWithPage
    ),
    example(
      "the page about the site has a card for each group and the source, with a sentence for each",
      builtWithCards
    ),
    example("the page about the site lists the parts of the site in order", builtWithParts),
    example("ready gives the same page about the site as content", builtWithReady),
  )

  private def cards(model: Model): List[Tag[Msg]] = Rendered.named(model, "li").filter(Rendered.hasClass(_, "card"))

  private def cardNames(model: Model): List[String] =
    cards(model).flatMap(card => Rendered.elements(card).filter(Rendered.hasClass(_, "card-name")).map(Rendered.textOf))

  private def h1(model: Model): List[String] = Rendered.named(model, "h1").map(Rendered.textOf)

  /** The `h2` headings in `main`, without the heading of the "Built with Scala" section of the footer. */
  private def contentH2(model: Model): List[String] =
    Rendered.named(model, "main").flatMap(Rendered.elements).filter(_.name === "h2").map(Rendered.textOf)

  private def countText(model: Model): List[String] =
    Rendered.all(model).filter(Rendered.hasClass(_, "count")).map(Rendered.textOf)

  private def groupTitles(model: Model): List[String] =
    Rendered.all(model).filter(Rendered.hasClass(_, "group-title")).map(Rendered.textOf)

  private def hrefs(tags: List[Tag[Msg]]): List[String] =
    tags.flatMap(Rendered.elements).filter(_.name === "a").flatMap(Rendered.attribute(_, "href"))

  private val all: Model = WebGens.sampleModel(Route.All)

  def allPage: Result = {
    val text = Rendered.all(all).filter(Rendered.hasClass(_, "hero")).map(Rendered.textOf).mkString
    Result.all(
      List(
        h1(all) ==== List("Who uses Scala, and where"),
        Result.assert(text.contains(Site.description(4, 3))).log(text),
        Rendered.named(all, "figure").length ==== 1,
        contentH2(all) ==== List("Index of places", "Companies"),
        countText(all) ==== List("4 companies"),
        hrefs(Rendered.all(all).filter(Rendered.hasClass(_, "more"))) ==== List("#/countries"),
      )
    )
  }

  def allCards: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val model = Model(Page.Known(Route.All), Arrival.LaterPage, DataState.Ready(catalog), Query.empty, Theme.Light)
      Result.all(
        List(
          cardNames(model).sorted ==== catalog.companies.map(_.name.value.value).sorted,
          countText(model) ==== List(Ui.companies(catalog.companies.length)),
        )
      )
    }

  def card: Result = {
    val found = cards(all).filter(card => Rendered.textOf(card).contains("Beta"))
    val links = found.flatMap(Rendered.elements).filter(_.name === "a")
    val text  = found.map(Rendered.textOf).mkString
    Result.all(
      List(
        found.length ==== 1,
        Result.assert(text.contains("Melbourne, Australia")).log(text),
        Result.assert(text.contains("Search services")).log(text),
        Result.assert(text.contains("Open source, Jan 2018")).log(text),
        Result.assert(text.contains("Status: Old evidence")).log(text),
        Result.assert(text.contains("(evidence for Beta, opens in a new tab)")).log(text),
        links
          .map(Rendered.attribute(_, "href")) ==== List(Some("#/country/au"), Some("https://github.com/beta/search")),
        found.flatMap(Rendered.elements).filter(_.name === "img").map(Rendered.attribute(_, "src")) ==== List(
          Some("flags/au.svg")
        ),
        found
          .flatMap(Rendered.elements)
          .filter(Rendered.hasClass(_, "dot"))
          .map(Rendered.attribute(_, "class")) ==== List(Some("dot old")),
        // A year with no month shows as the year.
        Result.assert(cards(all).map(Rendered.textOf).mkString.contains("Talk, 2023")).log("year"),
      )
    )
  }

  def mapMarkers: Result = {
    val markers = Rendered
      .named(all, "svg")
      .filter(svg => Rendered.attribute(svg, "role").contains("group"))
      .flatMap(Rendered.elements)
      .filter(_.name === "a")
    Result.all(
      List(
        markers.map(Rendered.attribute(_, "href")) ==== List(
          Some("#/country/au"),
          Some("#/country/pl"),
          Some("#/country/jp")
        ),
        markers.map(Rendered.attribute(_, "aria-label")) ==== List(
          Some("Australia, 2 companies"),
          Some("Poland, 1 company"),
          Some("Japan, 1 company"),
        ),
        markers.flatMap(Rendered.elements).filter(_.name === "title").map(Rendered.textOf) ==== List(
          "Australia, 2 companies",
          "Poland, 1 company",
          "Japan, 1 company",
        ),
        markers.flatMap(Rendered.elements).filter(_.name === "circle").map(Rendered.attribute(_, "class")) ==== List(
          Some("mark"),
          Some("mark"),
          Some("mark"),
        ),
        markers.flatMap(Rendered.elements).filter(_.name === "circle").map(Rendered.attribute(_, "cx")) ==== List(
          Some("134"),
          Some("19.5"),
          Some("138"),
        ),
      )
    )
  }

  def mapShape: Result = {
    val maps  = Rendered.named(all, "svg").filter(svg => Rendered.attribute(svg, "role").contains("group"))
    val paths = maps.flatMap(Rendered.elements).filter(_.name === "path")
    Result.all(
      List(
        maps.map(Rendered.attribute(_, "aria-label")) ==== List(Some(MapView.Label)),
        maps.map(Rendered.attribute(_, "viewBox")) ==== List(Some(scalausers.worldmap.WorldMap.viewBoxAttribute)),
        paths.map(Rendered.attribute(_, "class")) ==== List(Some("land")),
        paths.map(Rendered.attribute(_, "aria-hidden")) ==== List(Some("true")),
        paths.map(Rendered.attribute(_, "d")) ==== List(Some(scalausers.worldmap.WorldMap.landPath)),
        Rendered.named(all, "figcaption").map(Rendered.textOf) ==== List("Oceania 2Europe 1Asia 1"),
        hrefs(Rendered.named(all, "figcaption")) ==== List(
          "#/continent/oceania",
          "#/continent/europe",
          "#/continent/asia"
        ),
      )
    )
  }

  def index: Result = {
    val leaders = Rendered
      .all(all)
      .filter(Rendered.hasClass(_, "index"))
      .flatMap(Rendered.elements)
      .filter(Rendered.hasClass(_, "leader"))
    Result.all(
      List(
        leaders.map(Rendered.textOf) ==== List("Oceania2", "Australia2", "Europe1", "Poland1", "Asia1", "Japan1"),
        leaders.map(Rendered.attribute(_, "href")) ==== List(
          Some("#/continent/oceania"),
          Some("#/country/au"),
          Some("#/continent/europe"),
          Some("#/country/pl"),
          Some("#/continent/asia"),
          Some("#/country/jp"),
        ),
        Rendered.named(all, "h3").filter(Rendered.hasClass(_, "index-continent")).length ==== 3,
      )
    )
  }

  def continentsPage: Result = {
    val model = WebGens.sampleModel(Route.Continents)
    Result.all(
      List(
        h1(model) ==== List("Continents"),
        groupTitles(model) ==== List("Oceania2", "Europe1", "Asia1"),
        hrefs(Rendered.all(model).filter(Rendered.hasClass(_, "group-title"))) ==== List(
          "#/continent/oceania",
          "#/continent/europe",
          "#/continent/asia",
        ),
        cardNames(model) ==== List("Alpha", "Beta", "Delta", "Gamma"),
        Rendered.named(model, "figure").length ==== 1,
        countText(model) ==== List("4 companies"),
      )
    )
  }

  def continentPage: Result = {
    val model   = WebGens.sampleModel(Route.ContinentOf(Continent.Oceania))
    val circles = Rendered.named(model, "circle").map(circle => Rendered.attribute(circle, "class"))
    val caption = Rendered.named(model, "figcaption").flatMap(Rendered.elements).filter(_.name === "a")
    Result.all(
      List(
        h1(model) ==== List("Oceania"),
        cardNames(model) ==== List("Alpha", "Beta"),
        groupTitles(model) ==== List("Australia2"),
        // The markers of the other continents are first, so that they are under the markers of the continent.
        circles ==== List(Some("mark dim"), Some("mark dim"), Some("mark")),
        caption.map(Rendered.attribute(_, "aria-current")) ==== List(Some("page"), None, None),
        Rendered
          .named(model, "nav")
          .filter(Rendered.hasClass(_, "one"))
          .map(Rendered.attribute(_, "aria-label")) ==== List(
          Some("Countries in Oceania")
        ),
        hrefs(Rendered.named(model, "nav").filter(Rendered.hasClass(_, "crumbs"))) ==== List("#/continents"),
        Result
          .assert(
            Rendered.all(model).filter(Rendered.hasClass(_, "lede")).map(Rendered.textOf) === List(
              "2 companies in 1 country"
            )
          )
          .log("lede"),
        countText(model) ==== List("2 companies"),
      )
    )
  }

  def emptyContinent: Result = {
    val model = WebGens.sampleModel(Route.ContinentOf(Continent.Africa))
    Result.all(
      List(
        h1(model) ==== List("Africa"),
        Rendered.all(model).filter(Rendered.hasClass(_, "lede")).map(Rendered.textOf) ==== List(
          "The data has no company on this continent yet"
        ),
        cards(model).length ==== 0,
        Rendered.all(model).filter(Rendered.hasClass(_, "bar")).length ==== 0,
        Rendered.named(model, "input").length ==== 0,
      )
    )
  }

  def countriesPage: Result = {
    val model = WebGens.sampleModel(Route.Countries)
    Result.all(
      List(
        h1(model) ==== List("Countries"),
        groupTitles(model) ==== List("Australia2", "Japan1", "Poland1"),
        hrefs(Rendered.all(model).filter(Rendered.hasClass(_, "group-title"))) ==== List(
          "#/country/au",
          "#/country/jp",
          "#/country/pl"
        ),
        Rendered.named(model, "h2").filter(Rendered.hasClass(_, "index-continent")).map(Rendered.textOf) ==== List(
          "Oceania2",
          "Europe1",
          "Asia1",
        ),
        cardNames(model) ==== List("Alpha", "Beta", "Gamma", "Delta"),
        Rendered.named(model, "figure").length ==== 0,
      )
    )
  }

  def countryPage: Result = {
    val model = WebGens.sampleModel(Route.CountryOf(WebGens.au))
    val title = Rendered.named(model, "h1")
    Result.all(
      List(
        title.map(Rendered.textOf) ==== List("Australia"),
        title.flatMap(Rendered.elements).filter(_.name === "img").map(Rendered.attribute(_, "src")) ==== List(
          Some("flags/au.svg")
        ),
        Rendered.all(model).filter(Rendered.hasClass(_, "lede")).map(Rendered.textOf) ==== List(
          "2 companies with public evidence of Scala work, and with the headquarters or an office in Australia"
        ),
        hrefs(Rendered.named(model, "nav").filter(Rendered.hasClass(_, "crumbs"))) ==== List(
          "#/continents",
          "#/continent/oceania"
        ),
        cardNames(model) ==== List("Alpha", "Beta"),
        groupTitles(model) ==== Nil,
        countText(model) ==== List("2 companies"),
        Rendered
          .all(WebGens.sampleModel(Route.CountryOf(WebGens.jp)))
          .filter(Rendered.hasClass(_, "lede"))
          .map(Rendered.textOf) ==== List(
          "1 company with public evidence of Scala work, and with the headquarters or an office in Japan"
        ),
      )
    )
  }

  def notFound: Result = {
    val unknown = WebGens.sampleModel(Route.CountryOf(Country.Code("aq")))
    val missing = WebGens.sampleModel(Route.All).copy(page = Page.NotFound("#/nothing/here"))
    Result.all(
      List(
        h1(unknown) ==== List("No companies for this country"),
        Rendered.all(unknown).filter(Rendered.hasClass(_, "lede")).map(Rendered.textOf) ==== List(
          "The data has no company in a country with the code AQ."
        ),
        hrefs(Rendered.all(unknown).filter(Rendered.hasClass(_, "more"))) ==== List("#/countries"),
        cards(unknown).length ==== 0,
        h1(missing) ==== List("Page not found"),
        Rendered.all(missing).filter(Rendered.hasClass(_, "lede")).map(Rendered.textOf) ==== List(
          "The site has no page with the address #/nothing/here."
        ),
        hrefs(Rendered.all(missing).filter(Rendered.hasClass(_, "more"))) ==== List("#/"),
        cards(missing).length ==== 0,
      )
    )
  }

  private def statusGroup(model: Model): List[Tag[Msg]] =
    Rendered.all(model).filter(Rendered.hasClass(_, "seg")).flatMap(Rendered.elements).filter(_.name === "button")

  def statusButtons: Result = {
    val old = all.copy(query = Query("", Status.OldEvidence.some, none[EvidenceType]))
    Result.all(
      List(
        statusGroup(all).map(Rendered.textOf) ==== List("All", "Active", "Old evidence", "Closed"),
        statusGroup(all)
          .map(Rendered.attribute(_, "aria-pressed")) ==== List(
          Some("true"),
          Some("false"),
          Some("false"),
          Some("false")
        ),
        statusGroup(old)
          .map(Rendered.attribute(_, "aria-pressed")) ==== List(
          Some("false"),
          Some("false"),
          Some("true"),
          Some("false")
        ),
        statusGroup(all).map(Rendered.click) ==== List(
          Some(Msg.StatusChosen(None)),
          Some(Msg.StatusChosen(Some(Status.Active))),
          Some(Msg.StatusChosen(Some(Status.OldEvidence))),
          Some(Msg.StatusChosen(Some(Status.Closed))),
        ),
        statusGroup(all)
          .flatMap(Rendered.elements)
          .filter(Rendered.hasClass(_, "dot"))
          .map(Rendered.attribute(_, "class")) ==== List(Some("dot active"), Some("dot old"), Some("dot closed")),
        Rendered.all(all).filter(Rendered.hasClass(_, "seg")).map(Rendered.attribute(_, "aria-label")) ==== List(
          Some("Status")
        ),
      )
    )
  }

  def evidenceSelect: Result = {
    val talk                                  = all.copy(query = Query("", none[Status], EvidenceType.Talk.some))
    def options(model: Model): List[Tag[Msg]] = Rendered.named(model, "option")
    Result.all(
      List(
        options(all).map(Rendered.textOf) ==== ("All types" :: EvidenceType.all.map(EvidenceType.label)),
        options(all).map(Rendered.attribute(_, "value")) ==== (Some("all") :: EvidenceType
          .all
          .map(kind => Some(EvidenceType.slug(kind)))),
        options(all).filter(option => Rendered.attribute(option, "selected").nonEmpty).map(Rendered.textOf) ==== List(
          "All types"
        ),
        options(talk).filter(option => Rendered.attribute(option, "selected").nonEmpty).map(Rendered.textOf) ==== List(
          "Talk"
        ),
        Rendered.named(all, "label").filter(Rendered.hasClass(_, "field")).map(Rendered.textOf(_).take(9)) ==== List(
          "Evidence "
        ),
      )
    )
  }

  def filtered: Result = {
    val old    = all.copy(query = Query("", Status.OldEvidence.some, none[EvidenceType]))
    val text   = all.copy(query = Query("kraków", none[Status], none[EvidenceType]))
    val both   =
      WebGens.sampleModel(Route.Countries).copy(query = Query("a", Status.Active.some, EvidenceType.Talk.some))
    val inputs = Rendered.named(text, "input")
    Result.all(
      List(
        cardNames(old) ==== List("Beta"),
        countText(old) ==== List("1 of 4 companies"),
        cardNames(text) ==== List("Delta"),
        countText(text) ==== List("1 of 4 companies"),
        inputs.map(Rendered.attribute(_, "value")) ==== List(Some("kraków")),
        cardNames(both) ==== List("Gamma"),
        groupTitles(both) ==== List("Japan1"),
        countText(both) ==== List("1 of 4 companies"),
        // The index of places and the map keep the counts of all companies.
        Rendered.named(old, "figcaption").map(Rendered.textOf) ==== List("Oceania 2Europe 1Asia 1"),
      )
    )
  }

  def noMatch: Result = {
    val model = all.copy(query = Query("no such company", none[Status], none[EvidenceType]))
    val empty = Rendered.all(model).filter(Rendered.hasClass(_, "empty"))
    Result.all(
      List(
        cards(model).length ==== 0,
        countText(model) ==== List("0 of 4 companies"),
        empty.map(Rendered.textOf) ==== List(
          "No company matches the search and the filtersRemove the search and the filters"
        ),
        empty.flatMap(Rendered.elements).filter(_.name === "button").map(Rendered.click) ==== List(
          Some(Msg.FiltersCleared)
        ),
      )
    )
  }

  def searchBoxes: Result = {
    def boxes(route: Route): List[Option[String]] =
      Rendered
        .named(WebGens.sampleModel(route), "label")
        .filter(Rendered.hasClass(_, "search"))
        .map(Rendered.attribute(_, "class"))
    def inputs(route: Route): List[Tag[Msg]]      = Rendered.named(WebGens.sampleModel(route), "input")
    Result.all(
      List(
        boxes(Route.All) ==== List(Some("search")),
        boxes(Route.Continents) ==== List(Some("search inline-search")),
        boxes(Route.Countries) ==== List(Some("search inline-search")),
        boxes(Route.ContinentOf(Continent.Asia)) ==== List(Some("search inline-search")),
        boxes(Route.CountryOf(WebGens.pl)) ==== List(Some("search inline-search")),
        inputs(Route.All).map(Rendered.attribute(_, "type")) ==== List(Some("search")),
        inputs(Route.All).map(Rendered.attribute(_, "id")) ==== List(Some(Ids.Search)),
        Rendered.named(all, "label").filter(Rendered.hasClass(_, "search")).map(Rendered.textOf) ==== List(
          "Search companies"
        ),
      )
    )
  }

  def searchInput: Property =
    for {
      route <- WebGens.genRoute.filter(route => route =!= Route.ContinentOf(Continent.Africa)).log("route")
      text  <- Gen.string(Gen.alphaNum, Range.linear(0, 12)).log("text")
    } yield {
      val model  = WebGens.sampleModel(route)
      val inputs = Rendered.named(model, "input")
      // A page with no companies, for example a continent with no data or the page about the site, has no search box.
      val known  = route match {
        case Route.CountryOf(code) => WebGens.sampleCatalog.country(code).nonEmpty
        case Route.ContinentOf(continent) => WebGens.sampleCatalog.countries.exists(_.continent === continent)
        case Route.All | Route.Continents | Route.Countries => true
        // The page about the site has no companies, so it has no search box.
        case Route.BuiltWithScala => false
      }
      inputs.map(Rendered.valueEvent(_, "input", text)) ==== (if (known) List(Some(Msg.SearchChanged(text))) else Nil)
    }

  def evidenceChange: Result = {
    val selects = Rendered.named(all, "select")
    Result.all(
      List(
        selects.length ==== 1,
        selects.map(Rendered.valueEvent(_, "change", "talk")) ==== List(
          Some(Msg.EvidenceChosen(Some(EvidenceType.Talk)))
        ),
        selects.map(Rendered.valueEvent(_, "change", "adopter-list")) ==== List(
          Some(Msg.EvidenceChosen(Some(EvidenceType.AdopterList)))
        ),
        selects.map(Rendered.valueEvent(_, "change", "all")) ==== List(Some(Msg.EvidenceChosen(None))),
      )
    )
  }

  private def heroClasses(model: Model): List[Option[String]] =
    Rendered.named(model, "section").filter(Rendered.hasClass(_, "hero")).map(Rendered.attribute(_, "class"))

  private def searchCount(model: Model): List[String] =
    Rendered.all(model).filter(Rendered.hasClass(_, "search-count")).map(Rendered.textOf)

  private def markerClasses(model: Model): List[Option[String]] =
    Rendered.named(model, "circle").map(Rendered.attribute(_, "class"))

  private def markerLabels(model: Model): List[Option[String]] =
    Rendered
      .named(model, "svg")
      .filter(svg => Rendered.attribute(svg, "role").contains("group"))
      .flatMap(Rendered.elements)
      .filter(_.name === "a")
      .map(Rendered.attribute(_, "aria-label"))

  def resultsMode: Result = {
    val model    = all.copy(query = Query(" kraków ", none[Status], none[EvidenceType]))
    val noMatch  = all.copy(query = Query("no such company", none[Status], none[EvidenceType]))
    val filtered = all.copy(query = Query("australia", Status.OldEvidence.some, none[EvidenceType]))
    Result.all(
      List(
        heroClasses(model) ==== List(Some("hero searching")),
        Rendered.all(model).filter(Rendered.hasClass(_, "index")).length ==== 0,
        contentH2(model) ==== List("Companies"),
        searchCount(model) ==== List("1 of 4 companies"),
        cardNames(model) ==== List("Delta"),
        // The search box and the map stay.
        Rendered.named(model, "input").map(Rendered.attribute(_, "value")) ==== List(Some(" kraków ")),
        Rendered.named(model, "figure").length ==== 1,
        // The count in the bar is the one that a screen reader says, so the count at the search box is plain text.
        Rendered.all(model).filter(Rendered.hasClass(_, "search-count")).map(Rendered.attribute(_, "role")) ==== List(
          None
        ),
        searchCount(noMatch) ==== List("0 of 4 companies"),
        // With a filter too, the count at the search box is the count of the filter bar.
        searchCount(filtered) ==== List("1 of 4 companies"),
        searchCount(filtered) ==== Rendered.all(filtered).filter(Rendered.hasClass(_, "count")).map(Rendered.textOf),
      )
    )
  }

  def noResultsMode: Result = {
    val filter = all.copy(query = Query("  ", Status.OldEvidence.some, EvidenceType.OpenSource.some))
    Result.all(
      List(all, filter).flatMap { model =>
        List(
          heroClasses(model) ==== List(Some("hero")),
          Rendered.all(model).filter(Rendered.hasClass(_, "index")).length ==== 1,
          contentH2(model) ==== List("Index of places", "Companies"),
          searchCount(model) ==== Nil,
        )
      }
    )
  }

  def mapFollowsQuery: Result = {
    val text   = all.copy(query = Query("kraków", none[Status], none[EvidenceType]))
    val old    = all.copy(query = Query("", Status.OldEvidence.some, none[EvidenceType]))
    val inAsia = WebGens.sampleModel(Route.Continents).copy(query = Query("a", none[Status], EvidenceType.Talk.some))
    val both   = all.copy(query = Query("australia", none[Status], none[EvidenceType]))
    Result.all(
      List(
        // With no search and no filter, each marker is red and has the count of the country.
        markerClasses(all) ==== List(Some("mark"), Some("mark"), Some("mark")),
        markerLabels(all) ==== List(
          Some("Australia, 2 companies"),
          Some("Poland, 1 company"),
          Some("Japan, 1 company")
        ),
        // The markers with no match are first, so that they are under the red markers.
        markerClasses(text) ==== List(Some("mark dim"), Some("mark dim"), Some("mark")),
        markerLabels(text) ==== List(
          Some("Australia, no match in 2 companies"),
          Some("Japan, no match in 1 company"),
          Some("Poland, 1 match in 1 company"),
        ),
        markerClasses(old) ==== List(Some("mark dim"), Some("mark dim"), Some("mark")),
        markerLabels(old) ==== List(
          Some("Poland, no match in 1 company"),
          Some("Japan, no match in 1 company"),
          Some("Australia, 1 match in 2 companies"),
        ),
        markerLabels(inAsia) ==== List(
          Some("Australia, no match in 2 companies"),
          Some("Poland, no match in 1 company"),
          Some("Japan, 1 match in 1 company"),
        ),
        markerLabels(both) ==== List(
          Some("Poland, no match in 1 company"),
          Some("Japan, no match in 1 company"),
          Some("Australia, 2 matches in 2 companies"),
        ),
        // The size of a marker does not change with the search.
        Rendered.named(text, "circle").map(Rendered.attribute(_, "r")).sorted ==== Rendered
          .named(all, "circle")
          .map(Rendered.attribute(_, "r"))
          .sorted,
        // The caption keeps the counts of all companies.
        Rendered.named(text, "figcaption").map(Rendered.textOf) ==== List("Oceania 2Europe 1Asia 1"),
      )
    )
  }

  def mapOnContinentWithQuery: Result = {
    val oceania = WebGens.sampleModel(Route.ContinentOf(Continent.Oceania))
    val europe  = WebGens.sampleModel(Route.ContinentOf(Continent.Europe))
    val alpha   = Query("alpha", none[Status], none[EvidenceType])
    Result.all(
      List(
        markerClasses(oceania.copy(query = alpha)) ==== List(Some("mark dim"), Some("mark dim"), Some("mark")),
        markerLabels(oceania.copy(query = alpha)) ==== List(
          Some("Poland, no match in 1 company"),
          Some("Japan, no match in 1 company"),
          Some("Australia, 1 match in 2 companies"),
        ),
        // Alpha is in Australia, which is not in Europe. Poland is in Europe, but has no match.
        markerClasses(europe.copy(query = alpha)) ==== List(Some("mark dim"), Some("mark dim"), Some("mark dim")),
        markerClasses(europe) ==== List(Some("mark dim"), Some("mark dim"), Some("mark")),
      )
    )
  }

  def headingLevels: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val levels = Rendered.all(model).map(_.name).collect {
        case "h1" => 1
        case "h2" => 2
        case "h3" => 3
        case "h4" => 4
      }
      val steps  = levels.zip(levels.drop(1))
      Result.all(
        List(
          levels.headOption ==== Some(1),
          Result.assert(steps.forall { case (from, to) => to <= from + 1 }).log(levels.mkString(" ")),
        )
      )
    }

  private val aboutData: List[DataState] =
    List(DataState.Ready(WebGens.sampleCatalog), DataState.Loading, DataState.Failed(LoadError.HttpStatus(404)))

  private def about(data: DataState): Model =
    Model(Page.Known(Route.BuiltWithScala), Arrival.LaterPage, data, Query.empty, Theme.Light)

  private def inMain(model: Model): List[Tag[Msg]] = Rendered.named(model, "main").flatMap(Rendered.elements)

  def builtWithPage: Result =
    Result.all(
      aboutData.map { data =>
        val model = about(data)
        val text  = inMain(model).headOption.map(Rendered.textOf).getOrElse("")
        Result
          .all(
            List(
              h1(model) ==== List(TechStack.Heading),
              Result.assert(text.contains(TechStack.Eyebrow)).log(text),
              Result.assert(text.contains(TechStack.Intro)).log(text),
              Result.assert(text.contains(TechStack.Note)).log(text),
              contentH2(model) ==== List(TechStack.StackHeading, TechStack.PartsHeading),
              inMain(model).count(tag => Rendered.attribute(tag, "role").nonEmpty) ==== 0,
              inMain(model).count(_.name === "input") ==== 0,
            )
          )
          .log(data.toString)
      }
    )

  def builtWithCards: Result = {
    val model = about(DataState.Loading)
    val cards = inMain(model).filter(Rendered.hasClass(_, "stack-card"))
    val tools = TechStack.groups.flatMap(TechStack.tools) :+ TechStack.Source
    val terms = cards.flatMap(Rendered.elements).filter(_.name === "dt")
    val links = terms.flatMap(Rendered.elements).filter(_.name === "a")
    Result.all(
      List(
        cards.flatMap(Rendered.elements).filter(_.name === "h3").map(Rendered.textOf) ==== (TechStack
          .groups
          .map(TechStack.label) :+ "Source"),
        links.map(Rendered.attribute(_, "href")) ==== tools.map(tool => Some(tool.url.value)),
        links.map(Rendered.attribute(_, "target")) ==== tools.map(_ => Some("_blank")),
        terms.map(term => Rendered.textOf(term).takeWhile(_ =!= '(').trim) ==== tools.map(_.name.toValue),
        cards.flatMap(Rendered.elements).filter(_.name === "dd").map(Rendered.textOf) ==== tools.map(
          _.purpose.toValue
        ),
      )
    )
  }

  def builtWithParts: Result = {
    val model = about(DataState.Loading)
    val items = inMain(model).filter(Rendered.hasClass(_, "flow")).flatMap(Rendered.elements).filter(_.name === "li")
    Result.all(
      List(
        items.map(item => Rendered.elements(item).filter(_.name === "strong").map(Rendered.textOf)) ==== TechStack
          .parts
          .map(part => List(part.name.toValue)),
        items.map(Rendered.textOf) ==== TechStack.parts.map(part => part.name.toValue + part.does.toValue),
      )
    )
  }

  def builtWithReady: Result = {
    def html(content: List[tyrian.Html[Msg]]): String = tyrian.Html.div(content).render
    html(PageView.ready(WebGens.sampleCatalog, Page.Known(Route.BuiltWithScala), Query.empty)) ==== html(
      PageView.content(about(DataState.Loading))
    )
  }

  private def officeModel(route: Route): Model =
    Model(Page.Known(route), Arrival.LaterPage, DataState.Ready(WebGens.officeCatalog), Query.empty, Theme.Light)

  /** The text, the links and the flags of the card of `name` on the page of `route`. */
  private def officeCard(route: Route, name: String): (String, List[Option[String]], List[Option[String]]) = {
    val found = cards(officeModel(route)).filter(card => cardNames(card).contains(name))
    val parts = found.flatMap(Rendered.elements)
    (
      found.map(Rendered.textOf).mkString,
      parts.filter(_.name === "a").map(Rendered.attribute(_, "href")),
      parts.filter(_.name === "img").map(Rendered.attribute(_, "src")),
    )
  }

  private def cardNames(card: Tag[Msg]): List[String] =
    Rendered.elements(card).filter(Rendered.hasClass(_, "card-name")).map(Rendered.textOf)

  def officeCountryPage: Result =
    Result.all(
      List(
        cardNames(officeModel(Route.CountryOf(WebGens.jp))) ==== List("Alpha", "Gamma"),
        cardNames(officeModel(Route.CountryOf(WebGens.au))) ==== List("Alpha", "Beta", "Delta"),
        cardNames(officeModel(Route.All)) ==== List("Alpha", "Beta", "Delta", "Gamma"),
        Rendered
          .all(officeModel(Route.CountryOf(WebGens.jp)))
          .filter(Rendered.hasClass(_, "lede"))
          .map(Rendered.textOf) ==== List(
          "2 companies with public evidence of Scala work, and with the headquarters or an office in Japan"
        ),
      )
    )

  def headquartersLink: Result = {
    val (inOffice, officeLinks, officeFlags) = officeCard(Route.CountryOf(WebGens.jp), "Alpha")
    val (inHome, homeLinks, _)               = officeCard(Route.CountryOf(WebGens.au), "Alpha")
    val headquarters                         = cards(officeModel(Route.CountryOf(WebGens.jp)))
      .flatMap(Rendered.elements)
      .filter(Rendered.hasClass(_, "hq"))
    Result.all(
      List(
        Result.assert(inOffice.contains("Headquarters: Australia")).log(inOffice),
        headquarters.length ==== 1,
        headquarters.flatMap(Rendered.elements).filter(_.name === "a").map(Rendered.attribute(_, "href")) ==== List(
          Some("#/country/au")
        ),
        officeFlags ==== List(Some("flags/jp.svg"), Some("flags/au.svg")),
        Result.assert(officeLinks.headOption.flatten.contains("#/country/jp")).log(officeLinks.toString),
        Result.assert(!inHome.contains("Headquarters")).log(inHome),
        homeLinks ==== List(Some("#/country/au"), Some("https://alpha.example.com/blog/scala")),
      )
    )
  }

  def workFromHeadquarters: Result = {
    val (text, links, _) = officeCard(Route.CountryOf(WebGens.jp), "Alpha")
    Result.all(
      List(
        // The office in Japan has no city, so the place is the country only.
        Result.assert(text.startsWith("JapanStatus: Active")).log(text),
        Result.assert(text.contains("Scala work in Australia")).log(text),
        Result.assert(text.contains("Payments backend")).log(text),
        Result.assert(text.contains("Engineering blog, May 2024")).log(text),
        links ==== List(
          Some("#/country/jp"),
          Some("#/country/au"),
          Some("#/country/au"),
          Some("https://alpha.example.com/blog/scala"),
        ),
      )
    )
  }

  def ownOfficeWork: Result = {
    val (text, links, _) = officeCard(Route.CountryOf(WebGens.au), "Delta")
    Result.all(
      List(
        Result.assert(text.contains("Perth, Australia")).log(text),
        Result.assert(text.contains("Headquarters: Poland")).log(text),
        Result.assert(text.contains("Data pipelines")).log(text),
        Result.assert(text.contains("Job ad, Mar 2025")).log(text),
        Result.assert(!text.contains("Scala work in")).log(text),
        Result.assert(!text.contains("Scala consultancy")).log(text),
        links ==== List(Some("#/country/au"), Some("#/country/pl"), Some("https://delta.example.com/jobs/1")),
      )
    )
  }

  private def modelOf(catalog: Catalog, route: Route): Model =
    Model(Page.Known(route), Arrival.LaterPage, DataState.Ready(catalog), Query.empty, Theme.Light)

  private def withCompany(name: String)(change: Company => Company): Catalog =
    Catalog
      .from(
        WebGens.officeCatalog.countries,
        WebGens
          .officeCatalog
          .companies
          .map(company => if (company.name.value.value === name) change(company) else company),
      )
      .fold(errors => sys.error(errors.toList.mkString(", ")), identity)

  def closedCard: Result = {
    val catalog = withCompany("Alpha")(_.copy(closed = EvidenceDate.OfYear(EvidenceDate.Year(2023)).some))
    def alpha(route: Route): List[Tag[Msg]]               =
      cards(modelOf(catalog, route)).filter(card => cardNames(card).contains("Alpha"))
    def dots(found: List[Tag[Msg]]): List[Option[String]] =
      found.flatMap(Rendered.elements).filter(Rendered.hasClass(_, "dot")).map(Rendered.attribute(_, "class"))
    Result.all(
      List(
        dots(alpha(Route.CountryOf(WebGens.au))) ==== List(Some("dot closed")),
        dots(alpha(Route.CountryOf(WebGens.jp))) ==== List(Some("dot closed")),
        Result
          .assert(alpha(Route.CountryOf(WebGens.jp)).map(Rendered.textOf).mkString.contains("Status: Closed"))
          .log("status text"),
        cardNames(
          modelOf(catalog, Route.All).copy(query = Query("", Status.Closed.some, none[EvidenceType]))
        ) ==== List("Alpha"),
      )
    )
  }

  def teamCityCard: Result = {
    val melbourne                  = Company.City(NonBlankString("Melbourne")).some
    val catalog                    = withCompany("Alpha") { company =>
      company.copy(headquarters =
        company.headquarters.copy(work = company.headquarters.work.map(_.copy(city = melbourne)))
      )
    }
    def text(route: Route): String =
      cards(modelOf(catalog, route)).filter(card => cardNames(card).contains("Alpha")).map(Rendered.textOf).mkString
    Result.all(
      List(
        Result
          .assert(text(Route.CountryOf(WebGens.au)).contains("Sydney, Australia"))
          .log(text(Route.CountryOf(WebGens.au))),
        Result
          .assert(text(Route.CountryOf(WebGens.au)).contains("Scala team in Melbourne"))
          .log(text(Route.CountryOf(WebGens.au))),
        Result
          .assert(text(Route.CountryOf(WebGens.jp)).contains("Scala work in Melbourne, Australia"))
          .log(text(Route.CountryOf(WebGens.jp))),
      )
    )
  }
}
