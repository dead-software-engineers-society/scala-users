package scalausers.model

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object TypesSpec extends Properties {

  override def tests: List[Test] = List(
    property("a country code is 2 lower-case letters", countryCodeValid),
    property("a country code with another length is not valid", countryCodeLength),
    example("a country code in upper case, with a digit or with a space is not valid", countryCodeInvalid),
    property("an https URL with a host is valid", httpsUrlValid),
    example("a URL with another scheme, no host or a space is not valid", httpsUrlInvalid),
    property("a text with no space at the start or at the end is valid", textValid),
    example("an empty text, and a text with a space at the start or at the end, is not valid", textInvalid),
    property("a latitude is from -90 to 90, and a longitude is from -180 to 180", coordinates),
  )

  def countryCodeValid: Property =
    for {
      code <- Gen.string(Gen.lower, Range.singleton(2)).log("code")
    } yield CountryCode.from(code).map(_.value) ==== Right(code)

  def countryCodeLength: Property =
    for {
      code <- Gen.string(Gen.lower, Range.linear(0, 6)).filter(_.length =!= 2).log("code")
    } yield Result.assert(CountryCode.from(code).isLeft)

  def countryCodeInvalid: Result =
    Result.all(
      List("AU", "Au", "a1", "a ", "é1", "a-").map(code => Result.assert(CountryCode.from(code).isLeft).log(code))
    )

  def httpsUrlValid: Property =
    for {
      host <- Gen.string(Gen.lower, Range.linear(1, 12)).log("host")
      path <- Gen.string(Gen.alphaNum, Range.linear(0, 20)).log("path")
      url = s"https://$host.example.org/$path"
    } yield HttpsUrl.from(url).map(_.value) ==== Right(url)

  def httpsUrlInvalid: Result =
    Result.all(
      List(
        "http://example.org/a",
        "ftp://example.org/a",
        "example.org/a",
        "https://",
        "https:///path",
        "https://example",
        "https://example.org/a b",
        " https://example.org/",
        "",
      ).map(url => Result.assert(HttpsUrl.from(url).isLeft).log(url))
    )

  def textValid: Property =
    for {
      text <- scalausers.Gens.genWords(5).log("text")
    } yield Result.all(
      List(
        CompanyName.from(text).map(_.value) ==== Right(text),
        City.from(text).map(_.value) ==== Right(text),
        ScalaUse.from(text).map(_.value) ==== Right(text),
        CountryName.from(text).map(_.value) ==== Right(text),
      )
    )

  def textInvalid: Result =
    Result.all(
      List("", " ", " a", "a ", "\ta", "a\n").flatMap { text =>
        List(
          Result.assert(CompanyName.from(text).isLeft).log(s"CompanyName [$text]"),
          Result.assert(City.from(text).isLeft).log(s"City [$text]"),
          Result.assert(ScalaUse.from(text).isLeft).log(s"ScalaUse [$text]"),
          Result.assert(CountryName.from(text).isLeft).log(s"CountryName [$text]"),
        )
      }
    )

  def coordinates: Property =
    for {
      value <- Gen.double(Range.linearFrac(-400.0, 400.0)).log("value")
    } yield Result.all(
      List(
        Latitude.from(value).isRight ==== (value >= -90.0 && value <= 90.0),
        Longitude.from(value).isRight ==== (value >= -180.0 && value <= 180.0),
      )
    )
}
