package scalausers.model

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.syntax.*
import refined4s.types.all.*

object TypesSpec extends Properties {

  override def tests: List[Test] = List(
    property("a country code is 2 lower-case letters", countryCodeValid),
    property("a country code with another length is not valid", countryCodeLength),
    example("a country code in upper case, with a digit or with a space is not valid", countryCodeInvalid),
    property("an https URL with a host is valid", httpsUrlValid),
    example(
      "a URL with another scheme, no host with a dot, or a character that a URI does not allow is not valid",
      httpsUrlInvalid
    ),
    property("a text with no space at the start or at the end is valid", textValid),
    example("an empty text, and a text with a space at the start or at the end, is not valid", textInvalid),
    property(
      "a text with white space at the start or at the end is a NonBlankString, but the trim check rejects it",
      textNotTrimmed,
    ),
    property("a latitude is from -90 to 90, and a longitude is from -180 to 180", coordinates),
    property("an evidence year is from 2003 to 2100, and an evidence month is from 1 to 12", evidenceYearAndMonth),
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
    } yield Uri.from(url).flatMap(HttpsUrl.from).map(_.value.value) ==== Right(url)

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
        "https://example.org/a?b=\"c\"",
        "https://example.org/<a>",
        "https://.example.org/",
        "https://example..org/",
        " https://example.org/",
        "",
      ).map(url => Result.assert(Uri.from(url).flatMap(HttpsUrl.from).isLeft).log(url))
    )

  def textValid: Property =
    for {
      text <- scalausers.Gens.genWords(5).log("text")
    } yield Result.all(
      List(
        NonBlankString.from(text).flatMap(CompanyName.from).map(_.value.value) ==== Right(text),
        NonBlankString.from(text).flatMap(City.from).map(_.value.value) ==== Right(text),
        NonBlankString.from(text).flatMap(ScalaUse.from).map(_.value.value) ==== Right(text),
        NonBlankString.from(text).flatMap(CountryName.from).map(_.value.value) ==== Right(text),
      )
    )

  def textInvalid: Result =
    Result.all(
      List("", " ", " a", "a ", "\ta", "a\n").flatMap { text =>
        List(
          Result.assert(NonBlankString.from(text).flatMap(CompanyName.from).isLeft).log(s"CompanyName [$text]"),
          Result.assert(NonBlankString.from(text).flatMap(City.from).isLeft).log(s"City [$text]"),
          Result.assert(NonBlankString.from(text).flatMap(ScalaUse.from).isLeft).log(s"ScalaUse [$text]"),
          Result.assert(NonBlankString.from(text).flatMap(CountryName.from).isLeft).log(s"CountryName [$text]"),
        )
      }
    )

  /** `NonBlankString` rejects only an empty text and a text that is all white space. It does not trim, so
    * [[Text.isTrimmed]] is the only check that rejects white space at the start or at the end.
    */
  def textNotTrimmed: Property =
    for {
      words  <- scalausers.Gens.genWords(3).log("words")
      before <- Gen.element1("", " ", "\t", "\n").log("before")
      after  <- Gen.element1("", " ", "\t", "\n").filter(_.nonEmpty || before.nonEmpty).log("after")
      text = before + words + after
    } yield NonBlankString.from(text) match {
      case Right(nonBlank) =>
        Result.all(
          List(
            Result.assert(CompanyName.from(nonBlank).isLeft).log(s"CompanyName [$text]"),
            Result.assert(City.from(nonBlank).isLeft).log(s"City [$text]"),
            Result.assert(ScalaUse.from(nonBlank).isLeft).log(s"ScalaUse [$text]"),
            Result.assert(CountryName.from(nonBlank).isLeft).log(s"CountryName [$text]"),
          )
        )
      case Left(error) =>
        Result.failure.log(s"NonBlankString rejected [$text]: $error")
    }

  def coordinates: Property =
    for {
      value <- Gen.double(Range.linearFrac(-400.0, 400.0)).log("value")
    } yield Result.all(
      List(
        Latitude.from(value).isRight ==== (value >= -90.0 && value <= 90.0),
        Longitude.from(value).isRight ==== (value >= -180.0 && value <= 180.0),
      )
    )

  def evidenceYearAndMonth: Property =
    for {
      value <- Gen.int(Range.linear(-10, 2200)).log("value")
    } yield Result.all(
      List(
        EvidenceDate.EvidenceYear.from(value).isRight ==== (value >= 2003 && value <= 2100),
        value.refinedNewtype[EvidenceDate.EvidenceMonth].isRight ==== (value >= 1 && value <= 12),
      )
    )
}
