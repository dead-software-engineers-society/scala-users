package scalausers.app

import refined4s.types.all.*
import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import scalausers.{Gens, WebGens}
import scalausers.directory.Query
import scalausers.model.{Catalog, Company, Continent, Country, EvidenceType, Status}
import scalausers.router.Route
import scalausers.site.Theme

object UpdateSpec extends Properties {

  override def tests: List[Test] = List(
    property("NoOp changes nothing", noOp),
    property(
      "a new address shows its page, closes the menu of \"Add a company\", sets the title, moves the focus to the heading, and sends a page view when the data is not loading",
      routeChanged
    ),
    property("the first address does not move the focus and sends no page view", firstAddress),
    property("the data that loaded is in the model, the title is set again, and a page view is sent", dataLoaded),
    property("data that did not load gives the failed state with the reason, and a page view is sent", dataFailed),
    example("a page view has the title of the page, and none is sent while the data loads", pageViews),
    property("the search text and the filters change only the query", queryChanges),
    property("FiltersCleared removes the search text and the filters", filtersCleared),
    property("ThemeChosen sets the chosen theme, shows it and stores it", themeChosen),
    property("ThemeLoaded sets the theme and does nothing else", themeLoaded),
    property("a link to another site opens that address", followExternal),
    property("the skip button moves the focus to the heading", skipped),
    example("each page has its title", titles),
    example("Page.fromHref gives the page of an address", pages),
    example("the first model shows the page of the address while the data loads", initialModel),
    property(
      "a click on the button \"Add a company\" opens its menu when it is closed, and closes it when it is open",
      addMenuToggled
    ),
    property("AddMenuClosed closes the menu of \"Add a company\" and does nothing else", addMenuClosed),
    property("Escape closes the open menu of \"Add a company\" and moves the focus to its button", addMenuEscaped),
    property("Escape does nothing when the menu of \"Add a company\" is closed", addMenuEscapedClosed),
    property("only the Escape key closes the menu of \"Add a company\"", addMenuKeys),
    example(
      "a pointer press or a focus move outside the menu of \"Add a company\" closes it, and one inside does not",
      addMenuOutside
    ),
  )

  def noOp: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield Update.next(model, Msg.NoOp) ==== ((model, Nil))

  def routeChanged: Property =
    for {
      model <- WebGens.genModel.map(_.copy(arrival = Arrival.LaterPage)).log("model")
      page  <- WebGens.genPage.log("page")
    } yield Update.next(model, Msg.RouteChanged(page)) ==== (
      (
        model.copy(page = page, addMenu = AddMenu.Closed),
        List(Effect.SetTitle(Update.title(page, model.data)), Effect.FocusHeading) ++ pageView(page, model.data),
      )
    )

  def firstAddress: Property =
    for {
      model <- WebGens.genModel.map(_.copy(arrival = Arrival.FirstPage)).log("model")
      other <- WebGens.genPage.filter(_ =!= model.page).log("other")
    } yield {
      val (same, sameEffects)   = Update.next(model, Msg.RouteChanged(model.page))
      val (moved, movedEffects) = Update.next(model, Msg.RouteChanged(other))
      Result.all(
        List(
          same ==== model.copy(arrival = Arrival.LaterPage, addMenu = AddMenu.Closed),
          sameEffects ==== List(Effect.SetTitle(Update.title(model.page, model.data))),
          moved ==== model.copy(page = other, arrival = Arrival.LaterPage, addMenu = AddMenu.Closed),
          movedEffects ==== List(Effect.SetTitle(Update.title(other, model.data)), Effect.FocusHeading) ++
            pageView(other, model.data),
        )
      )
    }

  def dataLoaded: Property =
    for {
      model   <- WebGens.genModel.log("model")
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val data = DataState.Ready(catalog)
      Update.next(model, Msg.DataLoaded(catalog.asRight[LoadError])) ==== (
        (
          model.copy(data = data),
          List(Effect.SetTitle(Update.title(model.page, data)), Effect.TrackPageView(Update.title(model.page, data))),
        )
      )
    }

  def dataFailed: Property =
    for {
      model  <- WebGens.genModel.log("model")
      reason <- Gen.string(Gen.alphaNum, Range.linear(1, 30)).map(LoadError.RequestFailed.apply).log("reason")
    } yield {
      val data = DataState.Failed(reason)
      Update.next(model, Msg.DataLoaded(reason.asLeft[Catalog])) ==== (
        (model.copy(data = data), List(Effect.TrackPageView(Update.title(model.page, data))))
      )
    }

  /** The page view that a move to `page` sends: none while the data loads, because the title is not known yet. */
  private def pageView(page: Page, data: DataState): List[Effect] = data match {
    case DataState.Loading => Nil
    case DataState.Ready(_) | DataState.Failed(_) => List(Effect.TrackPageView(Update.title(page, data)))
  }

  def pageViews: Result = {
    val page    = Page.Known(Route.CompanyOf(Company.Slug("zalando")))
    val ready   = WebGens.sampleModel(Route.All)
    val loading = ready.copy(data = DataState.Loading)
    val failed  = ready.copy(data = DataState.Failed(LoadError.RequestFailed("offline")))
    Result.all(
      List(
        Update.next(ready, Msg.RouteChanged(page))._2.collect { case view: Effect.TrackPageView => view } ====
          List(Effect.TrackPageView(Update.title(page, ready.data))),
        Update.next(loading, Msg.RouteChanged(page))._2.collect { case view: Effect.TrackPageView => view } ==== Nil,
        Update.next(failed, Msg.RouteChanged(page))._2.collect { case view: Effect.TrackPageView => view } ====
          List(Effect.TrackPageView("zalando - Scala Users")),
      )
    )
  }

  def queryChanges: Property =
    for {
      model    <- WebGens.genModel.log("model")
      text     <- Gen.string(Gen.unicode, Range.linear(0, 12)).log("text")
      status   <- Gens.genStatus.option.log("status")
      evidence <- Gens.genEvidenceType.option.log("evidence")
    } yield Result.all(
      List(
        Update.next(model, Msg.SearchChanged(text)) ==== ((model.copy(query = model.query.copy(text = text)), Nil)),
        Update
          .next(model, Msg.StatusChosen(status)) ==== ((model.copy(query = model.query.copy(status = status)), Nil)),
        Update.next(model, Msg.EvidenceChosen(evidence)) ==== (
          (model.copy(query = model.query.copy(evidence = evidence)), Nil)
        ),
      )
    )

  def filtersCleared: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield Update.next(model, Msg.FiltersCleared) ==== ((model.copy(query = Query.empty), Nil))

  def themeChosen: Property =
    for {
      model <- WebGens.genModel.log("model")
      theme <- WebGens.genTheme.log("theme")
    } yield Update.next(model, Msg.ThemeChosen(theme)) ==== (
      (model.copy(theme = theme), List(Effect.ShowTheme(theme), Effect.StoreTheme(theme)))
    )

  def themeLoaded: Property =
    for {
      model <- WebGens.genModel.log("model")
      theme <- WebGens.genTheme.log("theme")
    } yield Update.next(model, Msg.ThemeLoaded(theme)) ==== ((model.copy(theme = theme), Nil))

  def followExternal: Property =
    for {
      model <- WebGens.genModel.log("model")
      url   <- Gens.genHttpsUrl.log("url")
    } yield Update
      .next(model, Msg.FollowExternal(url.value.value)) ==== ((model, List(Effect.OpenExternal(url.value.value))))

  def skipped: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield Update.next(model, Msg.SkippedToContent) ==== ((model, List(Effect.FocusHeading)))

  def titles: Result = {
    val ready = DataState.Ready(WebGens.sampleCatalog)
    Result.all(
      List(
        Update.title(Page.Known(Route.All), ready) ==== "Scala Users",
        Update.title(Page.Known(Route.Continents), ready) ==== "Continents - Scala Users",
        Update.title(Page.Known(Route.Countries), ready) ==== "Countries - Scala Users",
        Update.title(Page.Known(Route.ContinentOf(Continent.NorthAmerica)), ready) ==== "North America - Scala Users",
        Update.title(Page.Known(Route.CountryOf(WebGens.au)), ready) ==== "Australia - Scala Users",
        // The name of the country is not known before the data loads, and for a country that is not in the data.
        Update.title(Page.Known(Route.CountryOf(WebGens.au)), DataState.Loading) ==== "AU - Scala Users",
        Update.title(
          Page.Known(Route.CountryOf(WebGens.au)),
          DataState.Failed(LoadError.RequestFailed("x"))
        ) ==== "AU - Scala Users",
        Update.title(
          Page.Known(Route.CountryOf(Country.Code("aq"))),
          ready
        ) ==== "AQ - Scala Users",
        Update.title(Page.Known(Route.CompanyOf(Company.Slug("alpha"))), ready) ==== "Alpha - Scala Users",
        // The name of the company is not known before the data loads, and for a slug that no company has.
        Update.title(Page.Known(Route.CompanyOf(Company.Slug("alpha"))), DataState.Loading) ==== "alpha - Scala Users",
        Update.title(Page.Known(Route.CompanyOf(Company.Slug("nobody"))), ready) ==== "nobody - Scala Users",
        Update.title(Page.NotFound("#/x"), ready) ==== "Page not found - Scala Users",
        Update.title(Page.Known(Route.BuiltWithScala), ready) ==== "This site is built with Scala - Scala Users",
        Update.title(
          Page.Known(Route.BuiltWithScala),
          DataState.Loading
        ) ==== "This site is built with Scala - Scala Users",
      )
    )
  }

  def pages: Result =
    Result.all(
      List(
        Page.fromHref("") ==== Page.Known(Route.All),
        Page.fromHref("#/") ==== Page.Known(Route.All),
        Page.fromHref("#/country/au") ==== Page.Known(Route.CountryOf(WebGens.au)),
        Page.fromHref("https://scala-users.dses.io/#/continent/europe") ==== Page.Known(
          Route.ContinentOf(Continent.Europe)
        ),
        Page.fromHref("#/nothing") ==== Page.NotFound("#/nothing"),
        Page.fromHref("https://scala-users.dses.io/#/country/aus") ==== Page.NotFound("#/country/aus"),
      )
    )

  def initialModel: Result = {
    val page = Page.Known(Route.CountryOf(WebGens.au))
    Result.all(
      List(
        Model.initial(page, Theme.Dark) ==== Model(
          page,
          Arrival.FirstPage,
          DataState.Loading,
          Query.empty,
          Theme.Dark,
          AddMenu.Closed,
        ),
        Update.catalogOf(Model.initial(page, Theme.Dark)) ==== None,
        Update.catalogOf(WebGens.sampleModel(Route.All)) ==== Some(WebGens.sampleCatalog),
        Update.catalogOf(
          WebGens.sampleModel(Route.All).copy(query = Query("a", Status.Active.some, none[EvidenceType]))
        ) ==== Some(
          WebGens.sampleCatalog
        ),
      )
    )
  }

  def addMenuToggled: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val (opened, openedEffects) = Update.next(model.copy(addMenu = AddMenu.Closed), Msg.AddMenuToggled)
      val (closed, closedEffects) = Update.next(model.copy(addMenu = AddMenu.Open), Msg.AddMenuToggled)
      Result.all(
        List(
          opened ==== model.copy(addMenu = AddMenu.Open),
          openedEffects ==== Nil,
          closed ==== model.copy(addMenu = AddMenu.Closed),
          closedEffects ==== Nil,
        )
      )
    }

  def addMenuClosed: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield Update.next(model, Msg.AddMenuClosed) ==== ((model.copy(addMenu = AddMenu.Closed), Nil))

  def addMenuEscaped: Property =
    for {
      model <- WebGens.genModel.map(_.copy(addMenu = AddMenu.Open)).log("model")
    } yield Update.next(model, Msg.AddMenuEscaped) ==== (
      (model.copy(addMenu = AddMenu.Closed), List(Effect.FocusAddCompanyButton))
    )

  def addMenuEscapedClosed: Property =
    for {
      model <- WebGens.genModel.map(_.copy(addMenu = AddMenu.Closed)).log("model")
    } yield Update.next(model, Msg.AddMenuEscaped) ==== ((model, Nil))

  def addMenuKeys: Property =
    for {
      key <- Gen
               .choice1(
                 Gen.element1("Enter", " ", "Tab", "ArrowDown", "Esc", "escape", "a"),
                 Gen.string(Gen.alpha, Range.linear(0, 10)),
               )
               .filter(_ =!= "Escape")
               .log("key")
    } yield Result.all(
      List(
        AddMenu.onKey("Escape") ==== Some(Msg.AddMenuEscaped),
        AddMenu.onKey(key) ==== None,
      )
    )

  def addMenuOutside: Result =
    Result.all(
      List(
        AddMenu.onPointerOrFocus(inside = false) ==== Some(Msg.AddMenuClosed),
        AddMenu.onPointerOrFocus(inside = true) ==== None,
      )
    )
}
