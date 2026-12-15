package scalausers.view

import cats.syntax.all.*
import extras.render.syntax.*
import scalausers.app.Msg
import scalausers.directory.{ContinentCount, CountryCount}
import scalausers.model.{Company, Continent, Country}
import scalausers.router.Route
import scalausers.worldmap.WorldMap
import tyrian.*
import tyrian.Html.*
import tyrian.SVG.{circle, cx, cy, d, path, r, viewBox}

/** The world map: the land as dots, and one marker for each country. */
object MapView {

  val Label: String = "World map with one marker for each country that has companies"

  /** How a marker shows. */
  private enum Tone {

    /** Red: the country is on the continent of the page, and it has a company that matches. */
    case Strong

    /** Grey. */
    case Dim
  }

  /** `matches` is the number of companies of the country that match the search and the filters.
    * `None` means that there is no search and no filter.
    */
  private def spoken(place: CountryCount, matches: Option[Int]): String = {
    val name  = place.country.name.render
    val total = Ui.companies(place.count)
    matches match {
      case Some(0) => s"$name, no match in $total"
      case Some(count) => s"$name, ${Ui.counted(count, "match", "matches")} in $total"
      case None => s"$name, $total"
    }
  }

  private def marker(tone: Tone, name: String)(marker: WorldMap.Marker): Html[Msg] = {
    val country = marker.place.country
    val classes = tone match {
      case Tone.Strong => "mark"
      case Tone.Dim => "mark dim"
    }
    a(href := Route.render(Route.CountryOf(country.code)), attribute("aria-label", name))(
      title(text(name)),
      circle(
        cls := classes,
        cx := WorldMap.number(marker.x),
        cy := WorldMap.number(marker.y),
        r := WorldMap.number(marker.radius),
      ),
    )
  }

  /** The map with the markers of `strong` red and over the grey markers of the other countries. `spokenOf` is the name
    * of a marker for a screen reader. The size of a marker is always the number of all companies of the country.
    */
  private def draw(
    places: List[ContinentCount],
    highlight: Option[Continent],
    isStrong: WorldMap.Marker => Boolean,
    spokenOf: WorldMap.Marker => String,
  ): Html[Msg] = {
    def drawn(tone: Tone)(found: WorldMap.Marker): Html[Msg] = marker(tone, spokenOf(found))(found)

    val markers                     = WorldMap.markers(places.flatMap(_.countries))
    val (strong, dim)               = markers.partition(isStrong)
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
        land :: (dim.map(drawn(Tone.Dim)) ++ strong.map(drawn(Tone.Strong)))
      ),
      figcaption(continents),
    )
  }

  /** `highlight` is the continent of the page. `matches` has the number of matching companies of each country
    * that has a match, and it is `None` when there is no search and no filter.
    *
    * A marker is red when its country is on the continent of the page and has a match. The other markers are
    * grey and under the red markers.
    */
  def plate(
    places: List[ContinentCount],
    highlight: Option[Continent],
    matches: Option[Map[Country.Code, Int]],
  ): Html[Msg] = {
    def matchesOf(marker: WorldMap.Marker): Option[Int] =
      matches.map(_.getOrElse(marker.place.country.code, 0))

    def isStrong(marker: WorldMap.Marker): Boolean =
      highlight.forall(_ === marker.place.country.continent) && matchesOf(marker).forall(_ > 0)

    draw(places, highlight, isStrong, found => spoken(found.place, matchesOf(found)))
  }

  /** The map of a company page: the markers of the countries of the company are red, and the others are grey. */
  def companyPlate(places: List[ContinentCount], company: Company, countries: Set[Country.Code]): Html[Msg] = {
    def isStrong(marker: WorldMap.Marker): Boolean = countries.contains(marker.place.country.code)

    def spokenOf(marker: WorldMap.Marker): String = {
      val code = marker.place.country.code
      val name = marker.place.country.name.render
      if (code === company.headquarters.country) s"$name, the headquarters of ${company.name.render}"
      else if (countries.contains(code)) s"$name, an office of ${company.name.render}"
      else s"$name, ${Ui.companies(marker.place.count)}"
    }

    draw(places, none[Continent], isStrong, spokenOf)
  }
}
