package scalausers.worldmap

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import scalausers.Gens
import scalausers.directory.Directory

object WorldMapSpec extends Properties {

  override def tests: List[Test] = List(
    example("each row of the land has one character for each column, and only # and .", landRows),
    example("the land has dots where the continents are, and no dots in the oceans", landPlaces),
    example("the land path has one dot for each # of the land", landPath),
    property("each point of the world is inside the view box", insideViewBox),
    property("north is up and east is right", directions),
    property("a country with more companies has a larger marker", radius),
    property("markers has one marker for each country, with the largest first", markers),
    example("number writes 2 decimal places at most, with no zeros at the end", numbers),
    example("the view box has the land and a space around it", viewBox),
  )

  def landRows: Result =
    Result.all(
      List(
        Result.assert(WorldLand.rows.nonEmpty),
        Result.assert(WorldLand.rows.forall(_.length === WorldLand.Columns)).log("row length"),
        Result.assert(WorldLand.rows.forall(_.forall(c => c === '#' || c === '.'))).log("characters"),
        (WorldLand.North - (WorldLand.rows.length - 1) * WorldLand.Step) ==== WorldLand.South,
        (WorldLand.West + (WorldLand.Columns - 1) * WorldLand.Step) ==== WorldLand.East,
      )
    )

  def landPlaces: Result =
    Result.all(
      List(
        // Germany, the middle of Australia, Brazil, the middle of the United States
        WorldLand.isLand(50.0, 10.0) ==== true,
        WorldLand.isLand(-25.0, 135.0) ==== true,
        WorldLand.isLand(-10.0, -52.5) ==== true,
        WorldLand.isLand(40.0, -100.0) ==== true,
        // Small islands with an office of a company of the data: the Falkland Islands and Mauritius
        WorldLand.isLand(-51.8, -59.5) ==== true,
        WorldLand.isLand(-20.3, 57.6) ==== true,
        // the Pacific Ocean, the Atlantic Ocean, the Indian Ocean
        WorldLand.isLand(0.0, -140.0) ==== false,
        WorldLand.isLand(30.0, -45.0) ==== false,
        WorldLand.isLand(-30.0, 80.0) ==== false,
        // outside the rows
        WorldLand.isLand(89.0, 10.0) ==== false,
        WorldLand.isLand(-80.0, 10.0) ==== false,
      )
    )

  def landPath: Result = {
    val dots = WorldLand.rows.map(_.count(_ === '#')).sum
    Result.all(
      List(
        Result.assert(dots > 1000).log(s"${dots.toString} dots"),
        WorldMap.landPath.sliding(1).count(_ === "M") ==== dots,
        Result.assert(WorldMap.landPath.matches("(M-?[0-9.]+ -?[0-9.]+h0)+")).log("path shape"),
      )
    )
  }

  def insideViewBox: Property =
    for {
      latitude  <- Gen.double(Range.linearFrac(WorldLand.South, WorldLand.North)).log("latitude")
      longitude <- Gen.double(Range.linearFrac(WorldLand.West, WorldLand.East)).log("longitude")
    } yield {
      val (x, y) = (WorldMap.x(longitude), WorldMap.y(latitude))
      val box    = WorldMap.viewBox
      Result.all(
        List(
          Result.assert(x >= box.minX && x <= box.minX + box.width).log(s"x ${x.toString}"),
          Result.assert(y >= box.minY && y <= box.minY + box.height).log(s"y ${y.toString}"),
        )
      )
    }

  def directions: Property =
    for {
      a <- Gen.double(Range.linearFrac(-50.0, 70.0)).log("a")
      b <- Gen.double(Range.linearFrac(-50.0, 70.0)).filter(_ =!= a).log("b")
    } yield Result.all(
      List(
        (WorldMap.y(a) < WorldMap.y(b)) ==== (a > b),
        (WorldMap.x(a) < WorldMap.x(b)) ==== (a < b),
      )
    )

  def radius: Property =
    for {
      small <- Gen.int(Range.linear(1, 200)).log("small")
      more  <- Gen.int(Range.linear(1, 200)).log("more")
    } yield Result.all(
      List(
        Result.assert(WorldMap.markerRadius(small) < WorldMap.markerRadius(small + more)),
        Result.assert(WorldMap.markerRadius(small) > 0.0),
      )
    )

  def numbers: Result =
    Result.all(
      List(
        WorldMap.number(0.0) ==== "0",
        WorldMap.number(134.0) ==== "134",
        WorldMap.number(-170.0) ==== "-170",
        WorldMap.number(19.5) ==== "19.5",
        WorldMap.number(-2.5) ==== "-2.5",
        WorldMap.number(-92.04) ==== "-92.04",
        WorldMap.number(1.05) ==== "1.05",
        WorldMap.number(0.004) ==== "0",
        WorldMap.number(-0.5) ==== "-0.5",
        WorldMap.number(2.296) ==== "2.3",
        WorldMap.number(5.25) ==== "5.25",
      )
    )

  def viewBox: Result =
    Result.all(
      List(
        WorldMap.viewBoxAttribute ==== "-176 -98.04 362 168.35",
        WorldMap.viewBox ==== WorldMap
          .ViewBox(-176.0, WorldMap.y(78.0) - 6.0, 362.0, WorldMap.y(-54.5) - WorldMap.y(78.0) + 12.0),
      )
    )

  def markers: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val counts  = Directory.places(catalog).flatMap(_.countries)
      val markers = WorldMap.markers(counts)
      Result.all(
        List(
          markers.map(_.place.country.code.value).sorted ==== catalog.countries.map(_.code.value).sorted,
          markers.map(_.place.count) ==== markers.map(_.place.count).sorted.reverse,
          Result.all(markers.map { marker =>
            val position = marker.place.country.position
            Result.all(
              List(
                marker.x ==== WorldMap.x(position.longitude.value),
                marker.y ==== WorldMap.y(position.latitude.value),
                marker.radius ==== WorldMap.markerRadius(marker.place.count),
              )
            )
          }),
        )
      )
    }
}
