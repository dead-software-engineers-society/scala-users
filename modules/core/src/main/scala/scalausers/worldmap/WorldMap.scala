package scalausers.worldmap

import cats.syntax.all.*
import scalausers.directory.CountryCount

/** The geometry of the world map of the site, in the units of its SVG view box.
  *
  * One unit is one degree of longitude. The latitude is stretched a little, so that the continents do
  * not look flat.
  */
object WorldMap {

  final case class ViewBox(minX: Double, minY: Double, width: Double, height: Double)

  /** A marker of a country: a circle at the point of the country, whose size shows the number of companies. */
  final case class Marker(place: CountryCount, x: Double, y: Double, radius: Double)

  private val LatitudeStretch: Double = 1.18

  /** The space around the land, so that a marker at the edge is not cut. */
  private val Padding: Double = 6.0

  def x(longitude: Double): Double = longitude

  def y(latitude: Double): Double = -latitude * LatitudeStretch

  val viewBox: ViewBox = ViewBox(
    minX = x(WorldLand.West) - Padding,
    minY = y(WorldLand.North) - Padding,
    width = x(WorldLand.East) - x(WorldLand.West) + 2 * Padding,
    height = y(WorldLand.South) - y(WorldLand.North) + 2 * Padding,
  )

  /** The radius of a land dot. */
  val DotRadius: Double = 0.62

  /** The radius grows with the square root of the count, so the area of the circle shows the count. */
  def markerRadius(count: Int): Double = 1.5 + math.sqrt(count.toDouble) * 0.8

  /** One marker for each country, with the largest first, so that a small marker is drawn over a large one. */
  def markers(places: List[CountryCount]): List[Marker] =
    places
      .sortBy(place => -place.count)
      .map { place =>
        val position = place.country.position
        Marker(place, x(position.longitude.value), y(position.latitude.value), markerRadius(place.count))
      }

  /** A number for an SVG attribute, with 2 decimal places at most, and the same text on the JVM and in JavaScript. */
  def number(value: Double): String = {
    val scaled   = math.round(value * 100)
    val sign     = if (scaled < 0) "-" else ""
    val whole    = math.abs(scaled) / 100
    val fraction = math.abs(scaled) % 100
    if (fraction === 0L) s"$sign${whole.toString}"
    else if (fraction % 10 === 0L) s"$sign${whole.toString}.${(fraction / 10).toString}"
    else s"$sign${whole.toString}.${if (fraction < 10) "0" else ""}${fraction.toString}"
  }

  def viewBoxAttribute: String =
    List(viewBox.minX, viewBox.minY, viewBox.width, viewBox.height).map(number).mkString(" ")

  /** The land as one SVG path: a line of length 0 for each dot. With a round line cap, each line shows as a
    * dot, so the map is one element and not 2,400 circles.
    */
  lazy val landPath: String =
    WorldLand
      .rows
      .zipWithIndex
      .flatMap {
        case (row, rowIndex) =>
          val yText = number(y(WorldLand.North - rowIndex * WorldLand.Step))
          row.zipWithIndex.collect {
            case (character, columnIndex) if character === '#' =>
              s"M${number(x(WorldLand.West + columnIndex * WorldLand.Step))} ${yText}h0"
          }
      }
      .mkString
}
