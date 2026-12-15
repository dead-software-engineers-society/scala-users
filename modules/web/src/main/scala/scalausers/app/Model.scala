package scalausers.app

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import scalausers.directory.Query
import scalausers.model.Catalog
import scalausers.router.Route
import scalausers.site.Theme

/** The page that the address asks for. */
enum Page derives Eq {
  case Known(route: Route)

  /** The address has a hash that is not a page of the site. */
  case NotFound(address: String)
}

object Page {

  /** The page of an address or of a link. */
  def fromHref(href: String): Page =
    Route.fromHref(href).fold(Page.NotFound(href.dropWhile(_ =!= '#')))(Page.Known.apply)
}

/** The data of the site: the web app loads it when it starts. */
enum DataState derives Eq {
  case Loading
  case Ready(catalog: Catalog)
  case Failed(error: LoadError)
}

/** Whether the visitor has moved to another page after the page loaded. The first page keeps the focus
  * where the browser put it. A later page moves the focus to its heading.
  */
enum Arrival derives Eq {
  case FirstPage
  case LaterPage
}

/** Whether the menu of the button "Add a company" in the header shows. */
enum AddMenu derives Eq {
  case Closed
  case Open
}

object AddMenu {

  /** The message for a key that the visitor presses while the menu is open. */
  def onKey(key: String): Option[Msg] = Option.when(key === "Escape")(Msg.AddMenuEscaped)

  /** The message for a pointer press or a focus move while the menu is open. `inside` is `true` when it is in the
    * menu or its button.
    */
  def onPointerOrFocus(inside: Boolean): Option[Msg] = Option.unless(inside)(Msg.AddMenuClosed)
}

final case class Model(
  page: Page,
  arrival: Arrival,
  data: DataState,
  query: Query,
  theme: Theme,
  addMenu: AddMenu,
) derives Eq

object Model {

  def initial(page: Page, theme: Theme): Model =
    Model(
      page = page,
      arrival = Arrival.FirstPage,
      data = DataState.Loading,
      query = Query.empty,
      theme = theme,
      addMenu = AddMenu.Closed,
    )
}
