package scalausers.model

import cats.syntax.all.*
import cats.{Eq, Order, Show}
import extras.render.Render
import extras.render.syntax.*
import hedgehog.*
import hedgehog.runner.*
import io.circe.syntax.*
import io.circe.{Decoder, Encoder, Json}
import refined4s.types.all.*
import scalausers.Gens

/** Tests of the type-class instances that each refined type and newtype of the model derives: `Eq`, `Show`,
  * `Order`, `Render` and the circe codec. Each instance must act as the instance of the value in the type.
  */
object RefinedTypesSpec extends Properties {

  override def tests: List[Test] = List(
    property("Country.Code: value, Eq, Show, Render and the codec use the code", countryCode),
    property("Country.Name: value, Eq, Show, Render and the codec use the name", countryName),
    property("Company.Name: value, Eq, Show, Render and the codec use the name", companyName),
    property("Company.City: value, Eq, Show, Render and the codec use the city", companyCity),
    property("Company.ScalaUse: value, Eq, Show, Render and the codec use the text", companyScalaUse),
    property("GeoPoint.Latitude: value, Eq, Order, Show, Render and the codec use the number", latitude),
    property("GeoPoint.Longitude: value, Eq, Order, Show, Render and the codec use the number", longitude),
    property("HttpsUrl: value, Eq, Show, Render and the codec use the URL", httpsUrl),
    property("EvidenceDate.Year: value, Eq, Order, Show and Render use the year", year),
    property("EvidenceDate.Month: toValue, Eq, Order, Show and Render use the month", month),
    example("a JSON value that is not valid for a type does not decode", invalidJson),
  )

  private val genText: Gen[String] = Gens.genWords(3)

  private val genIsoCode: Gen[String] = Gen.elementUnsafe(IsoCountryCodes.All.toList.sorted)

  /** `Eq`, `Show` and `Render` of `a` and `b` act as the instances of their values `x` and `y`. */
  private def eqShowRender[A: Eq: Show: Render, V: Eq: Show](a: A, b: A, x: V, y: V): List[Result] =
    List(
      (a === b) ==== (x === y),
      (a === a) ==== true,
      a.show ==== x.show,
      a.render ==== x.show,
    )

  /** `Order` of `a` and `b` acts as the order of their values `x` and `y`. */
  private def order[A: Order, V: Order](a: A, b: A, x: V, y: V): Result =
    (Order[A].compare(a, b).sign ==== Order[V].compare(x, y).sign).log(s"compare ${x.toString} and ${y.toString}")

  /** The codec writes the value as JSON, and reads it back. */
  private def codec[A: Encoder: Decoder: Eq: Show, V: Encoder](a: A, x: V): List[Result] =
    List(
      a.asJson ==== x.asJson,
      a.asJson.as[A].leftMap(_.getMessage).map(_.show) ==== Right(a.show),
      Result.assert(a.asJson.as[A].exists(_ === a)).log(s"decode(encode(${a.show}))"),
    )

  def countryCode: Property =
    for {
      x <- genIsoCode.log("x")
      y <- Gen.choice1(genIsoCode, Gen.constant(x)).log("y")
    } yield {
      val a = Country.Code.unsafeFrom(x)
      val b = Country.Code.unsafeFrom(y)
      Result.all(((a.value ==== x) :: eqShowRender(a, b, x, y)) ++ codec(a, x))
    }

  /** The text types are refined types of `NonBlankString`, so `value` gives the `NonBlankString`. */
  private def textType[A: Eq: Show: Render: Encoder: Decoder](
    from: NonBlankString => Either[String, A],
    valueOf: A => NonBlankString,
  ): Property =
    for {
      x <- genText.log("x")
      y <- Gen.choice1(genText, Gen.constant(x)).log("y")
    } yield {
      val result = for {
        a <- NonBlankString.from(x).flatMap(from)
        b <- NonBlankString.from(y).flatMap(from)
      } yield Result.all(((valueOf(a).value ==== x) :: eqShowRender(a, b, x, y)) ++ codec(a, x))
      result.fold(error => Result.failure.log(error), identity)
    }

  def countryName: Property     = textType(Country.Name.from, _.value)
  def companyName: Property     = textType(Company.Name.from, _.value)
  def companyCity: Property     = textType(Company.City.from, _.value)
  def companyScalaUse: Property = textType(Company.ScalaUse.from, _.value)

  private def coordinate[A: Eq: Order: Show: Render: Encoder: Decoder](
    limit: Double,
    from: Double => Either[String, A],
    valueOf: A => Double,
  ): Property =
    for {
      x <- Gen.double(Range.linearFracFrom(0.0, -limit, limit)).log("x")
      y <- Gen.choice1(Gen.double(Range.linearFracFrom(0.0, -limit, limit)), Gen.constant(x)).log("y")
    } yield {
      val result = for {
        a <- from(x)
        b <- from(y)
      } yield Result.all(
        ((valueOf(a) ==== x) :: order(a, b, x, y) :: eqShowRender(a, b, x, y)) ++ codec(a, x)
      )
      result.fold(error => Result.failure.log(error), identity)
    }

  def latitude: Property  = coordinate(90.0, GeoPoint.Latitude.from, _.value)
  def longitude: Property = coordinate(180.0, GeoPoint.Longitude.from, _.value)

  def httpsUrl: Property =
    for {
      host <- Gen.string(Gen.lower, Range.linear(1, 12)).log("host")
      path <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("path")
      same <- Gen.boolean.log("same")
      x = s"https://$host.example.org/$path"
      y = if (same) x else s"https://$host.example.org/$path/other"
    } yield {
      val result = for {
        a <- Uri.from(x).flatMap(HttpsUrl.from)
        b <- Uri.from(y).flatMap(HttpsUrl.from)
      } yield Result.all(((a.value.value ==== x) :: eqShowRender(a, b, x, y)) ++ codec(a, x))
      result.fold(error => Result.failure.log(error), identity)
    }

  def year: Property =
    for {
      a <- Gens.genYear.log("a")
      b <- Gen.choice1(Gens.genYear, Gen.constant(a)).log("b")
    } yield Result.all(order(a, b, a.value, b.value) :: eqShowRender(a, b, a.value, b.value))

  def month: Property =
    for {
      a <- Gens.genMonth.log("a")
      b <- Gen.choice1(Gens.genMonth, Gen.constant(a)).log("b")
    } yield Result.all(
      Result.assert(a.toValue >= 1 && a.toValue <= 12).log(a.toValue.toString) ::
        order(a, b, a.toValue, b.toValue) :: eqShowRender(a, b, a.toValue, b.toValue)
    )

  def invalidJson: Result =
    Result.all(
      List(
        Result.assert(Json.fromString("zz").as[Country.Code].isLeft).log("Country.Code zz"),
        Result.assert(Json.fromString("AU").as[Country.Code].isLeft).log("Country.Code AU"),
        Result.assert(Json.fromInt(1).as[Country.Code].isLeft).log("Country.Code 1"),
        Result.assert(Json.fromString(" Australia").as[Country.Name].isLeft).log("Country.Name with a space"),
        Result.assert(Json.fromString("").as[Country.Name].isLeft).log("Country.Name empty"),
        Result.assert(Json.fromString("Acme ").as[Company.Name].isLeft).log("Company.Name with a space"),
        Result.assert(Json.fromString("\tSydney").as[Company.City].isLeft).log("Company.City with a tab"),
        Result.assert(Json.fromString("   ").as[Company.ScalaUse].isLeft).log("Company.ScalaUse blank"),
        Result.assert(Json.fromDoubleOrNull(90.5).as[GeoPoint.Latitude].isLeft).log("Latitude 90.5"),
        Result.assert(Json.fromDoubleOrNull(-180.5).as[GeoPoint.Longitude].isLeft).log("Longitude -180.5"),
        Result.assert(Json.fromString("http://example.org/").as[HttpsUrl].isLeft).log("HttpsUrl with http"),
      )
    )
}
