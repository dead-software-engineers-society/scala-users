package scalausers.view

import cats.syntax.all.*
import scalausers.app.Msg
import scalausers.directory.ContinentCount
import scalausers.model.Continent
import scalausers.router.Route
import scalausers.worldmap.WorldMap
import tyrian.*
import tyrian.Html.*
import tyrian.SVG.{circle, cx, cy, d, path, r, viewBox}

/** The world map: the land as dots, and one marker for each country. */
object MapView {

  val Label: String = "World map with one marker for each country that has companies"

  private def marker(highlight: Option[Continent])(marker: WorldMap.Marker): Html[Msg] = {
    val country = marker.place.country
    val name    = s"${country.name.value}, ${Ui.companies(marker.place.count)}"
    val dimmed  = highlight.exists(_ =!= country.continent)
    a(href := Route.render(Route.CountryOf(country.code)), attribute("aria-label", name))(
      title(text(name)),
      circle(
        cls := (if (dimmed) "mark dim" else "mark"),
        cx := WorldMap.number(marker.x),
        cy := WorldMap.number(marker.y),
        r := WorldMap.number(marker.radius),
      ),
    )
  }

  /** `highlight` is the continent of the page. The markers of the other continents are grey and under its markers. */
  def plate(places: List[ContinentCount], highlight: Option[Continent]): Html[Msg] = {
    val markers                     = WorldMap.markers(places.flatMap(_.countries))
    val (inContinent, outside)      = markers.partition(m => highlight.forall(_ === m.place.country.continent))
    val land: Html[Msg]             = path(cls := "land", d := WorldMap.landPath, attribute("aria-hidden", "true"))
    val continents: List[Html[Msg]] = places.map { place =>
      val isCurrent = highlight.exists(_ === place.continent)
      a(List(href := Route.render(Route.ContinentOf(place.continent))) ++ Ui.current(isCurrent))(
        text(s"${Continent.name(place.continent)} "),
        span(cls := "num")(text(place.count.toString)),
      )
    }
    figure(cls := "plate")(
      svg(viewBox := WorldMap.viewBoxAttribute, role := "group", attribute("aria-label", Label))(
        land :: (outside ++ inContinent).map(marker(highlight))
      ),
      figcaption(continents),
    )
  }
}
