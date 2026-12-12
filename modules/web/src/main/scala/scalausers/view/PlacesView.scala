package scalausers.view

import scalausers.app.Msg
import scalausers.directory.{ContinentCount, CountryCount}
import scalausers.model.Continent
import scalausers.router.Route
import tyrian.*
import tyrian.Html.*

/** The index of places: each continent with its countries and their counts. */
object PlacesView {

  /** The level of the heading of a continent: 2 for `h2`, 3 for `h3`. */
  enum HeadingLevel {
    case Two
    case Three
  }

  private def country(place: CountryCount): Html[Msg] =
    li(
      Ui.leader(
        Route.CountryOf(place.country.code),
        isCurrent = false,
        List(Ui.flag(place.country.code), span(cls := "name")(text(place.country.name.value))),
        place.count,
      )
    )

  private def heading(level: HeadingLevel, place: ContinentCount): Html[Msg] = {
    val link = Ui.leader(
      Route.ContinentOf(place.continent),
      isCurrent = false,
      List(span(cls := "name")(text(Continent.name(place.continent)))),
      place.count,
    )
    level match {
      case HeadingLevel.Two => h2(cls := "index-continent")(link)
      case HeadingLevel.Three => h3(cls := "index-continent")(link)
    }
  }

  /** All continents, each with a heading that is a link to its page. */
  def index(places: List[ContinentCount], level: HeadingLevel): Html[Msg] =
    div(cls := "index")(
      places.map(place => section(heading(level, place), ul(place.countries.map(country))))
    )

  /** The countries of one continent, with no heading: the page of the continent has the heading. */
  def countriesOf(place: ContinentCount): Html[Msg] =
    nav(cls := "index one", attribute("aria-label", s"Countries in ${Continent.name(place.continent)}"))(
      ul(place.countries.map(country))
    )
}
