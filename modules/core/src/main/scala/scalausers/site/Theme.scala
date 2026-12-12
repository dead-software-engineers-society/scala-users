package scalausers.site

import cats.Eq
import cats.syntax.all.*

/** The colors of the site. The value is in the attribute [[Site.ThemeAttribute]] of `<html>` and in `localStorage`. */
enum Theme {
  case Light
  case Dark
}

object Theme {

  val all: List[Theme] = List(Theme.Light, Theme.Dark)

  given themeEq: Eq[Theme] = Eq.fromUniversalEquals

  def slug(theme: Theme): String = theme match {
    case Theme.Light => "light"
    case Theme.Dark => "dark"
  }

  def fromSlug(slug: String): Option[Theme] = all.find(theme => Theme.slug(theme) === slug)

  def other(theme: Theme): Theme = theme match {
    case Theme.Light => Theme.Dark
    case Theme.Dark => Theme.Light
  }
}
