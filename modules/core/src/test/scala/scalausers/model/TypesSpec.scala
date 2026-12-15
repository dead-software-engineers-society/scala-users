package scalausers.model

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.syntax.*
import refined4s.types.all.*

import scala.compiletime.testing.typeChecks

object TypesSpec extends Properties {

  override def tests: List[Test] = List(
    property("each ISO 3166-1 alpha-2 code in lower case is a valid country code", countryCodeValid),
    property(
      "2 lower-case letters that are not an ISO 3166-1 alpha-2 code are not a valid country code",
      countryCodeNotIso
    ),
    example("the ISO 3166-1 alpha-2 codes are 249 codes of 2 lower-case letters", isoCountryCodes),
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
    property("groups of lower-case letters and digits with one - between 2 groups are a valid slug", slugValid),
    example(
      "a slug that is empty, or has upper case, a space, another character, or a - at the start, at the end or 2 times, is not valid",
      slugInvalid
    ),
    property("a latitude is from -90 to 90, and a longitude is from -180 to 180", coordinates),
    property("an evidence year is from 2003 to 2100, and an evidence month is from 1 to 12", evidenceYearAndMonth),
    example(
      "a literal year, latitude, longitude, country code, country name, company text or slug is checked at compile time",
      literalsAtCompileTime
    ),
  )

  def countryCodeValid: Property =
    for {
      code <- Gen.elementUnsafe(IsoCountryCodes.All.toList.sorted).log("code")
    } yield Country.Code.from(code).map(_.value) ==== Right(code)

  def countryCodeNotIso: Property =
    for {
      code <- Gen.string(Gen.lower, Range.singleton(2)).filter(code => !IsoCountryCodes.All.contains(code)).log("code")
    } yield Result.assert(Country.Code.from(code).isLeft)

  def isoCountryCodes: Result =
    Result.all(
      (IsoCountryCodes.All.size ==== 249) ::
        IsoCountryCodes.All.toList.sorted.map(code => Result.assert(code.matches("[a-z]{2}")).log(code))
    )

  def countryCodeLength: Property =
    for {
      code <- Gen.string(Gen.lower, Range.linear(0, 6)).filter(_.length =!= 2).log("code")
    } yield Result.assert(Country.Code.from(code).isLeft)

  def countryCodeInvalid: Result =
    Result.all(
      List("AU", "Au", "a1", "a ", "é1", "a-").map(code => Result.assert(Country.Code.from(code).isLeft).log(code))
    )

  def slugValid: Property =
    for {
      groups <- Gen.string(Gen.choice1(Gen.lower, Gen.digit), Range.linear(1, 8)).list(Range.linear(1, 5)).log("groups")
      slug = groups.mkString("-")
    } yield Company.Slug.from(slug).map(_.value) ==== Right(slug)

  def slugInvalid: Result =
    Result.all(
      List("", "-", "X-twitter", "x twitter", "x_twitter", "x--twitter", "-x", "x-", "dé", "x/y", "x.com").map(slug =>
        Result.assert(Company.Slug.from(slug).isLeft).log(slug)
      )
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
        NonBlankString.from(text).flatMap(Company.Name.from).map(_.value.value) ==== Right(text),
        NonBlankString.from(text).flatMap(Company.City.from).map(_.value.value) ==== Right(text),
        NonBlankString.from(text).flatMap(Company.ScalaUse.from).map(_.value.value) ==== Right(text),
        NonBlankString.from(text).flatMap(Country.Name.from).map(_.value.value) ==== Right(text),
      )
    )

  def textInvalid: Result =
    Result.all(
      List("", " ", " a", "a ", "\ta", "a\n").flatMap { text =>
        List(
          Result.assert(NonBlankString.from(text).flatMap(Company.Name.from).isLeft).log(s"Company.Name [$text]"),
          Result.assert(NonBlankString.from(text).flatMap(Company.City.from).isLeft).log(s"Company.City [$text]"),
          Result
            .assert(NonBlankString.from(text).flatMap(Company.ScalaUse.from).isLeft)
            .log(s"Company.ScalaUse [$text]"),
          Result.assert(NonBlankString.from(text).flatMap(Country.Name.from).isLeft).log(s"Country.Name [$text]"),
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
            Result.assert(Company.Name.from(nonBlank).isLeft).log(s"Company.Name [$text]"),
            Result.assert(Company.City.from(nonBlank).isLeft).log(s"Company.City [$text]"),
            Result.assert(Company.ScalaUse.from(nonBlank).isLeft).log(s"Company.ScalaUse [$text]"),
            Result.assert(Country.Name.from(nonBlank).isLeft).log(s"Country.Name [$text]"),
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
        GeoPoint.Latitude.from(value).isRight ==== (value >= -90.0 && value <= 90.0),
        GeoPoint.Longitude.from(value).isRight ==== (value >= -180.0 && value <= 180.0),
      )
    )

  def evidenceYearAndMonth: Property =
    for {
      value <- Gen.int(Range.linear(-10, 2200)).log("value")
    } yield Result.all(
      List(
        EvidenceDate.Year.from(value).isRight ==== (value >= 2003 && value <= 2100),
        value.refinedNewtype[EvidenceDate.Month].isRight ==== (value >= 1 && value <= 12),
      )
    )

  def literalsAtCompileTime: Result =
    Result.all(
      List(
        Result.assert(typeChecks("EvidenceDate.Year(2003)")).log("EvidenceDate.Year(2003)"),
        Result.assert(typeChecks("EvidenceDate.Year(2100)")).log("EvidenceDate.Year(2100)"),
        Result.assert(!typeChecks("EvidenceDate.Year(2002)")).log("EvidenceDate.Year(2002)"),
        Result.assert(!typeChecks("EvidenceDate.Year(2101)")).log("EvidenceDate.Year(2101)"),
        Result.assert(typeChecks("GeoPoint.Latitude(-90.0)")).log("GeoPoint.Latitude(-90.0)"),
        Result.assert(!typeChecks("GeoPoint.Latitude(90.5)")).log("GeoPoint.Latitude(90.5)"),
        Result.assert(typeChecks("GeoPoint.Longitude(180.0)")).log("GeoPoint.Longitude(180.0)"),
        Result.assert(!typeChecks("GeoPoint.Longitude(-180.5)")).log("GeoPoint.Longitude(-180.5)"),
        Result.assert(typeChecks("""Country.Code("au")""")).log("""Country.Code("au")"""),
        Result.assert(!typeChecks("""Country.Code("AU")""")).log("""Country.Code("AU")"""),
        Result.assert(!typeChecks("""Country.Code("aus")""")).log("""Country.Code("aus")"""),
        Result.assert(!typeChecks("""Country.Code("")""")).log("""Country.Code("")"""),
        Result.assert(!typeChecks("""Country.Code("zz")""")).log("""Country.Code("zz")"""),
        Result.assert(!typeChecks("""Country.Code("xk")""")).log("""Country.Code("xk")"""),
        Result
          .assert(typeChecks("""Country.Name(NonBlankString("Australia"))"""))
          .log("""Country.Name(NonBlankString("Australia"))"""),
        Result
          .assert(typeChecks("""Country.Name(NonBlankString("New Zealand"))"""))
          .log("""Country.Name(NonBlankString("New Zealand"))"""),
        Result
          .assert(!typeChecks("""Country.Name(NonBlankString(" Australia"))"""))
          .log("""Country.Name(NonBlankString(" Australia"))"""),
        Result
          .assert(!typeChecks("""Country.Name(NonBlankString("Australia\t"))"""))
          .log("""Country.Name(NonBlankString("Australia\t"))"""),
        Result
          .assert(!typeChecks("""{ val name = NonBlankString("Australia"); Country.Name(name) }"""))
          .log("a Country.Name of a value that is not a literal"),
        Result
          .assert(typeChecks("""Company.Name(NonBlankString("Acme"))"""))
          .log("""Company.Name(NonBlankString("Acme"))"""),
        Result
          .assert(!typeChecks("""Company.Name(NonBlankString(" Acme"))"""))
          .log("""Company.Name(NonBlankString(" Acme"))"""),
        Result
          .assert(!typeChecks("""Company.Name(NonBlankString("Acme\t"))"""))
          .log("""Company.Name(NonBlankString("Acme\t"))"""),
        Result
          .assert(!typeChecks("""{ val text = NonBlankString("Acme"); Company.Name(text) }"""))
          .log("a Company.Name of a value that is not a literal"),
        Result
          .assert(typeChecks("""Company.City(NonBlankString("Sydney"))"""))
          .log("""Company.City(NonBlankString("Sydney"))"""),
        Result
          .assert(!typeChecks("""Company.City(NonBlankString(" Sydney"))"""))
          .log("""Company.City(NonBlankString(" Sydney"))"""),
        Result
          .assert(!typeChecks("""Company.City(NonBlankString("Sydney\t"))"""))
          .log("""Company.City(NonBlankString("Sydney\t"))"""),
        Result
          .assert(!typeChecks("""{ val text = NonBlankString("Sydney"); Company.City(text) }"""))
          .log("a Company.City of a value that is not a literal"),
        Result
          .assert(typeChecks("""Company.ScalaUse(NonBlankString("Backend services"))"""))
          .log("""Company.ScalaUse(NonBlankString("Backend services"))"""),
        Result
          .assert(!typeChecks("""Company.ScalaUse(NonBlankString(" Backend services"))"""))
          .log("""Company.ScalaUse(NonBlankString(" Backend services"))"""),
        Result
          .assert(!typeChecks("""Company.ScalaUse(NonBlankString("Backend services\t"))"""))
          .log("""Company.ScalaUse(NonBlankString("Backend services\t"))"""),
        Result
          .assert(!typeChecks("""{ val text = NonBlankString("Backend services"); Company.ScalaUse(text) }"""))
          .log("a Company.ScalaUse of a value that is not a literal"),
        Result.assert(typeChecks("""Company.Slug("x-twitter")""")).log("""Company.Slug("x-twitter")"""),
        Result.assert(!typeChecks("""Company.Slug("X-twitter")""")).log("""Company.Slug("X-twitter")"""),
        Result.assert(!typeChecks("""Company.Slug("x--twitter")""")).log("""Company.Slug("x--twitter")"""),
        Result
          .assert(!typeChecks("""{ val slug = "x-twitter"; Company.Slug(slug) }"""))
          .log("a Company.Slug of a value that is not a literal"),
      )
    )
}
