package scalausers.app

import scalausers.model.{Catalog, EvidenceType, Status}
import scalausers.site.Theme

enum Msg {
  case NoOp

  /** The address changed: a click on a link of the site, the Back button, or the first address. */
  case RouteChanged(page: Page)

  /** A click on a link to another site that has no `target`. */
  case FollowExternal(href: String)

  case DataLoaded(result: Either[LoadError, Catalog])

  case SearchChanged(text: String)

  /** `None` is "all". */
  case StatusChosen(status: Option[Status])
  case EvidenceChosen(evidence: Option[EvidenceType])

  /** Removes the search text and the 2 filters. */
  case FiltersCleared

  /** The theme that the script in `index.html` set before the app started. */
  case ThemeLoaded(theme: Theme)

  /** A click on one of the theme buttons in the header. */
  case ThemeChosen(theme: Theme)

  /** The visitor used the "Skip to the content" button. */
  case SkippedToContent

  /** A click on the button "Add a company" in the header, which opens and closes its menu. */
  case AddMenuToggled

  /** A click on a link of the menu, or a click or a focus move outside the menu and its button. */
  case AddMenuClosed

  /** The visitor pressed Escape while the menu was open. */
  case AddMenuEscaped
}
