package scalausers.app

import cats.syntax.all.*
import extras.render.syntax.*
import scalausers.directory.Query
import scalausers.model.{Catalog, Continent}
import scalausers.router.Route
import scalausers.site.{Site, TechStack, Theme}

/** What the app must do outside the model. `Main` turns each effect into a command. */
enum Effect {

  /** Opens the address in this tab. */
  case OpenExternal(href: String)

  /** Keeps the choice of the visitor in `localStorage`. */
  case StoreTheme(theme: Theme)

  /** Sets the theme attribute of `<html>`, which the styles read. */
  case ShowTheme(theme: Theme)

  /** Sets the title of the document. */
  case SetTitle(title: String)

  /** After a move to another page: goes to the top of the page and moves the focus to the heading, so that
    * a screen reader reads the new page.
    */
  case FocusHeading

  /** Sends a page view to Google Analytics with the full address of the page, hash included, and this title. */
  case TrackPageView(title: String)

  /** Moves the focus to the button "Add a company", after Escape closed its menu. */
  case FocusAddCompanyButton
}

/** The update logic of the app, with no side effects. */
object Update {

  /** The title of the document for a page. */
  def title(page: Page, data: DataState): String = {
    val name = page match {
      case Page.Known(Route.All) => none[String]
      case Page.Known(Route.Continents) => "Continents".some
      case Page.Known(Route.Countries) => "Countries".some
      case Page.Known(Route.ContinentOf(continent)) => Continent.name(continent).some
      case Page.Known(Route.CountryOf(code)) =>
        val country = data match {
          case DataState.Ready(catalog) => catalog.country(code).map(_.name.render)
          case DataState.Loading | DataState.Failed(_) => none[String]
        }
        country.getOrElse(code.render.toUpperCase).some
      case Page.Known(Route.CompanyOf(slug)) =>
        val company = data match {
          case DataState.Ready(catalog) => catalog.company(slug).map(_.name.render)
          case DataState.Loading | DataState.Failed(_) => none[String]
        }
        company.getOrElse(slug.render).some
      case Page.NotFound(_) => "Page not found".some
      case Page.Known(Route.BuiltWithScala) => TechStack.Heading.some
    }
    name.fold(Site.Title)(value => s"$value - ${Site.Title}")
  }

  /** The page view for a move to `page`. While the data loads, the title of a country or a company page is not known
    * yet, so the page view waits for [[Msg.DataLoaded]].
    */
  private def pageView(page: Page, data: DataState): List[Effect] = data match {
    case DataState.Loading => Nil
    case DataState.Ready(_) | DataState.Failed(_) => List(Effect.TrackPageView(title(page, data)))
  }

  def next(model: Model, msg: Msg): (Model, List[Effect]) = msg match {
    case Msg.NoOp =>
      (model, Nil)

    case Msg.RouteChanged(page) =>
      val updated = model.copy(page = page, arrival = Arrival.LaterPage, addMenu = AddMenu.Closed)
      val moved   = model.arrival match {
        // The first address comes through the router too. It must not take the focus, and its page view is sent
        // when the data loads.
        case Arrival.FirstPage if model.page === page => Nil
        case Arrival.FirstPage | Arrival.LaterPage => Effect.FocusHeading :: pageView(page, model.data)
      }
      (updated, Effect.SetTitle(title(page, model.data)) :: moved)

    case Msg.FollowExternal(href) =>
      (model, List(Effect.OpenExternal(href)))

    case Msg.DataLoaded(Right(catalog)) =>
      val data = DataState.Ready(catalog)
      (
        model.copy(data = data),
        List(Effect.SetTitle(title(model.page, data)), Effect.TrackPageView(title(model.page, data)))
      )

    case Msg.DataLoaded(Left(error)) =>
      val data = DataState.Failed(error)
      (model.copy(data = data), List(Effect.TrackPageView(title(model.page, data))))

    case Msg.SearchChanged(text) =>
      (model.copy(query = model.query.copy(text = text)), Nil)

    case Msg.StatusChosen(status) =>
      (model.copy(query = model.query.copy(status = status)), Nil)

    case Msg.EvidenceChosen(evidence) =>
      (model.copy(query = model.query.copy(evidence = evidence)), Nil)

    case Msg.FiltersCleared =>
      (model.copy(query = Query.empty), Nil)

    case Msg.ThemeLoaded(theme) =>
      (model.copy(theme = theme), Nil)

    case Msg.ThemeChosen(theme) =>
      (model.copy(theme = theme), List(Effect.ShowTheme(theme), Effect.StoreTheme(theme)))

    case Msg.SkippedToContent =>
      (model, List(Effect.FocusHeading))

    case Msg.AddMenuToggled =>
      val toggled = model.addMenu match {
        case AddMenu.Closed => AddMenu.Open
        case AddMenu.Open => AddMenu.Closed
      }
      (model.copy(addMenu = toggled), Nil)

    case Msg.AddMenuClosed =>
      (model.copy(addMenu = AddMenu.Closed), Nil)

    case Msg.AddMenuEscaped =>
      model.addMenu match {
        case AddMenu.Open => (model.copy(addMenu = AddMenu.Closed), List(Effect.FocusAddCompanyButton))
        case AddMenu.Closed => (model, Nil)
      }
  }

  /** The catalog of a model whose data is ready. */
  def catalogOf(model: Model): Option[Catalog] = model.data match {
    case DataState.Ready(catalog) => catalog.some
    case DataState.Loading | DataState.Failed(_) => none[Catalog]
  }
}
