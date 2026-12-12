package scalausers.app

import cats.Eq
import cats.syntax.all.*
import scalausers.directory.Query
import scalausers.model.Catalog
import scalausers.router.Route
import scalausers.site.Theme

/** The page that the address asks for. */
enum Page {
  case Known(route: Route)

  /** The address has a hash that is not a page of the site. */
  case NotFound(address: String)
}

object Page {
  given pageEq: Eq[Page] = Eq.fromUniversalEquals

  /** The page of an address or of a link. */
  def fromHref(href: String): Page =
    Route.fromHref(href).fold(Page.NotFound(href.dropWhile(_ =!= '#')))(Page.Known.apply)
}

/** The data of the site: the web app loads it when it starts. */
enum DataState {
  case Loading
  case Ready(catalog: Catalog)
  case Failed(message: String)
}

/** Whether the visitor has moved to another page after the page loaded. The first page keeps the focus
  * where the browser put it. A later page moves the focus to its heading.
  */
enum Arrival {
  case FirstPage
  case LaterPage
}

final case class Model(page: Page, arrival: Arrival, data: DataState, query: Query, theme: Theme)

object Model {

  given modelEq: Eq[Model] = Eq.fromUniversalEquals

  def initial(page: Page, theme: Theme): Model =
    Model(page = page, arrival = Arrival.FirstPage, data = DataState.Loading, query = Query.empty, theme = theme)
}
