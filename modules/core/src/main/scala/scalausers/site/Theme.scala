package scalausers.site

import cats.Eq
import cats.derived.*
import cats.syntax.all.*

/** The colors of the site. The value is in the attribute [[Site.ThemeAttribute]] of `<html>` and in `localStorage`.
  * With [[Theme.System]], the styles follow the setting of the system, also when it changes while the page is open.
  */
enum Theme derives Eq {
  case Light
  case Dark
  case System
}

object Theme {

  /** The order of the theme buttons in the header: the system theme first, on the left. */
  val all: List[Theme] = List(Theme.System, Theme.Light, Theme.Dark)

  /** The theme of a visitor who has not chosen one. */
  val default: Theme = Theme.System

  def slug(theme: Theme): String = theme match {
    case Theme.Light => "light"
    case Theme.Dark => "dark"
    case Theme.System => "system"
  }

  def fromSlug(slug: String): Option[Theme] = all.find(theme => Theme.slug(theme) === slug)
}
