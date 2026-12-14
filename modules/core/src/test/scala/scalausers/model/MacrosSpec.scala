package scalausers.model

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.all.*

import scala.compiletime.testing.{typeCheckErrors, typeChecks}

/** Tests of [[TextMacros]], [[CountryMacros]] and [[CompanyMacros]]: the checks that they run at run time, and the
  * checks that they run at compile time for `apply` with a literal. The 2 checks must always agree.
  */
object MacrosSpec extends Properties {

  override def tests: List[Test] = List(
    property("TextMacros.isValid accepts a non-empty text with no white space at the start or at the end", textIsValid),
    property("the text check of each owner is TextMacros.isValid", ownerTextChecks),
    property("the text check agrees with from of each text type", textAgreesWithFrom),
    property("CountryMacros.isValidCode accepts only the ISO codes, and agrees with Country.Code.from", codeIsValid),
    example("Country.Code(literal) compiles only when the code is valid at run time", codeCompileTimeAgrees),
    example("Country.Name(literal) compiles only when the name is valid at run time", countryNameCompileTimeAgrees),
    example("Company.Name(literal) compiles only when the name is valid at run time", companyNameCompileTimeAgrees),
    example("the macro finds the literal in each form of NonBlankString, and in a constant expression", literalForms),
    example("an argument that is not a literal does not compile", notLiterals),
    example(
      "the compile error names the type and says to use from for a value that is not a literal",
      notLiteralErrors
    ),
    example("the compile error for a literal that is not valid says what the type expects", invalidLiteralErrors),
  )

  /** The text that the text types expect, written in another way than [[Text.isTrimmed]], so that the test does not
    * repeat the code that it checks.
    */
  private def expectedText(text: String): Boolean =
    text.nonEmpty && !Character.isWhitespace(text.head) && !Character.isWhitespace(text.last)

  private val genEdge: Gen[String] = Gen.element1("", " ", "\t", "\n", "\r")

  /** A text that has white space at the start or at the end, or none, or is empty, or is all white space. */
  private val genText: Gen[String] =
    for {
      before <- genEdge
      words  <- Gen.choice1(scalausers.Gens.genWords(3), Gen.constant(""))
      after  <- genEdge
    } yield before + words + after

  def textIsValid: Property =
    for {
      text <- genText.log("text")
    } yield TextMacros.isValid(text) ==== expectedText(text)

  def ownerTextChecks: Property =
    for {
      text <- genText.log("text")
    } yield Result.all(
      List(
        CountryMacros.isValidName(text) ==== TextMacros.isValid(text),
        CompanyMacros.isValidText(text) ==== TextMacros.isValid(text),
      )
    )

  def textAgreesWithFrom: Property =
    for {
      text <- genText.log("text")
    } yield {
      def accepts[A](from: NonBlankString => Either[String, A]): Boolean =
        NonBlankString.from(text).flatMap(from).isRight
      Result.all(
        List(
          accepts(Country.Name.from) ==== TextMacros.isValid(text),
          accepts(Company.Name.from) ==== TextMacros.isValid(text),
          accepts(Company.City.from) ==== TextMacros.isValid(text),
          accepts(Company.ScalaUse.from) ==== TextMacros.isValid(text),
        )
      )
    }

  def codeIsValid: Property =
    for {
      code <- Gen
                .choice1(
                  Gen.elementUnsafe(IsoCountryCodes.All.toList.sorted),
                  Gen.string(Gen.lower, Range.linear(0, 3)),
                  Gen.string(Gen.upper, Range.singleton(2)),
                )
                .log("code")
    } yield Result.all(
      List(
        CountryMacros.isValidCode(code) ==== IsoCountryCodes.All.contains(code),
        Country.Code.from(code).isRight ==== CountryMacros.isValidCode(code),
      )
    )

  /** `typeChecks` needs its code as a literal, so each case names the literal 2 times: in the code and at run time. */
  private def agrees(compiles: Boolean, validAtRunTime: Boolean, code: String): Result =
    (compiles ==== validAtRunTime).log(code)

  def codeCompileTimeAgrees: Result =
    Result.all(
      List(
        agrees(typeChecks("""Country.Code("au")"""), CountryMacros.isValidCode("au"), "au"),
        agrees(typeChecks("""Country.Code("nz")"""), CountryMacros.isValidCode("nz"), "nz"),
        agrees(typeChecks("""Country.Code("zw")"""), CountryMacros.isValidCode("zw"), "zw"),
        agrees(typeChecks("""Country.Code("zz")"""), CountryMacros.isValidCode("zz"), "zz"),
        agrees(typeChecks("""Country.Code("xk")"""), CountryMacros.isValidCode("xk"), "xk"),
        agrees(typeChecks("""Country.Code("AU")"""), CountryMacros.isValidCode("AU"), "AU"),
        agrees(typeChecks("""Country.Code("aus")"""), CountryMacros.isValidCode("aus"), "aus"),
        agrees(typeChecks("""Country.Code("a")"""), CountryMacros.isValidCode("a"), "a"),
        agrees(typeChecks("""Country.Code("")"""), CountryMacros.isValidCode(""), "empty"),
        // A check that the cases above can tell the 2 results apart.
        Result.assert(CountryMacros.isValidCode("au") && !CountryMacros.isValidCode("zz")).log("au and zz"),
      )
    )

  def countryNameCompileTimeAgrees: Result =
    Result.all(
      List(
        agrees(
          typeChecks("""Country.Name(NonBlankString("Australia"))"""),
          TextMacros.isValid("Australia"),
          "Australia"
        ),
        agrees(
          typeChecks("""Country.Name(NonBlankString("New Zealand"))"""),
          TextMacros.isValid("New Zealand"),
          "New Zealand"
        ),
        agrees(typeChecks("""Country.Name(NonBlankString("A"))"""), TextMacros.isValid("A"), "A"),
        agrees(
          typeChecks("""Country.Name(NonBlankString(" Australia"))"""),
          TextMacros.isValid(" Australia"),
          "space at the start"
        ),
        agrees(
          typeChecks("""Country.Name(NonBlankString("Australia "))"""),
          TextMacros.isValid("Australia "),
          "space at the end"
        ),
        agrees(
          typeChecks("""Country.Name(NonBlankString("\tAustralia"))"""),
          TextMacros.isValid("\tAustralia"),
          "tab at the start"
        ),
        agrees(
          typeChecks("""Country.Name(NonBlankString("Australia\n"))"""),
          TextMacros.isValid("Australia\n"),
          "line break at the end"
        ),
      )
    )

  def companyNameCompileTimeAgrees: Result =
    Result.all(
      List(
        agrees(typeChecks("""Company.Name(NonBlankString("Acme"))"""), TextMacros.isValid("Acme"), "Acme"),
        agrees(
          typeChecks("""Company.Name(NonBlankString("Acme Pty Ltd"))"""),
          TextMacros.isValid("Acme Pty Ltd"),
          "Acme Pty Ltd"
        ),
        agrees(
          typeChecks("""Company.Name(NonBlankString(" Acme"))"""),
          TextMacros.isValid(" Acme"),
          "space at the start"
        ),
        agrees(
          typeChecks("""Company.Name(NonBlankString("Acme "))"""),
          TextMacros.isValid("Acme "),
          "space at the end"
        ),
        agrees(
          typeChecks("""Company.Name(NonBlankString("\rAcme"))"""),
          TextMacros.isValid("\rAcme"),
          "carriage return at the start"
        ),
        agrees(typeChecks("""Company.City(NonBlankString("Sydney"))"""), TextMacros.isValid("Sydney"), "City Sydney"),
        agrees(
          typeChecks("""Company.City(NonBlankString("Sydney\t"))"""),
          TextMacros.isValid("Sydney\t"),
          "City tab at the end"
        ),
        agrees(
          typeChecks("""Company.ScalaUse(NonBlankString("Backend services"))"""),
          TextMacros.isValid("Backend services"),
          "ScalaUse"
        ),
        agrees(
          typeChecks("""Company.ScalaUse(NonBlankString(" Backend"))"""),
          TextMacros.isValid(" Backend"),
          "ScalaUse space at the start"
        ),
      )
    )

  def literalForms: Result =
    Result.all(
      List(
        Result.assert(typeChecks("""Company.Name(NonBlankString("Acme"))""")).log("NonBlankString(...)"),
        Result.assert(typeChecks("""Company.Name(NonBlankString.apply("Acme"))""")).log("NonBlankString.apply(...)"),
        Result.assert(typeChecks("""Company.Name(NonBlankString("Acme"): NonBlankString)""")).log("a typed argument"),
        Result.assert(typeChecks("""Company.Name({ NonBlankString("Acme") })""")).log("a block"),
        Result
          .assert(!typeChecks("""Company.Name(NonBlankString.apply(" Acme"))"""))
          .log("NonBlankString.apply(...) not valid"),
        Result
          .assert(!typeChecks("""Company.Name(NonBlankString(" Acme"): NonBlankString)"""))
          .log("a typed argument not valid"),
        Result.assert(!typeChecks("""Company.Name({ NonBlankString(" Acme") })""")).log("a block not valid"),
        // The compiler folds a concatenation of literals into one literal, so the macro checks the result.
        Result.assert(typeChecks("""Country.Code("a" + "u")""")).log("Country.Code of a concatenation"),
        Result.assert(!typeChecks("""Country.Code("z" + "z")""")).log("Country.Code of a concatenation not valid"),
      )
    )

  def notLiterals: Result =
    Result.all(
      List(
        Result.assert(!typeChecks("""{ val code = "au"; Country.Code(code) }""")).log("Country.Code of a val"),
        Result
          .assert(!typeChecks("""{ val name = NonBlankString("Acme"); Company.Name(name) }"""))
          .log("Company.Name of a val"),
        Result
          .assert(!typeChecks("""Company.Name(NonBlankString.unsafeFrom("Acme"))"""))
          .log("Company.Name of unsafeFrom"),
        Result
          .assert(!typeChecks("""{ def name: NonBlankString = NonBlankString("Acme"); Company.City(name) }"""))
          .log("Company.City of a def"),
      )
    )

  private def messages(errors: List[scala.compiletime.testing.Error]): String = errors.map(_.message).mkString("\n")

  private def mentions(errors: List[scala.compiletime.testing.Error], expected: String, code: String): Result =
    Result.assert(messages(errors).contains(expected)).log(s"$code\nexpected: $expected\nerrors: ${messages(errors)}")

  def notLiteralErrors: Result =
    Result.all(
      List(
        mentions(
          typeCheckErrors("""{ val code = "au"; Country.Code(code) }"""),
          "The argument of Country.Code.apply must be a string literal. If it is not known at compile time, use Country.Code.from.",
          "Country.Code of a val",
        ),
        mentions(
          typeCheckErrors("""{ val name = NonBlankString("Australia"); Country.Name(name) }"""),
          """The argument of Country.Name.apply must be NonBlankString with a string literal, for example Country.Name(NonBlankString("Australia")). If it is not known at compile time, use Country.Name.from.""",
          "Country.Name of a val",
        ),
        mentions(
          typeCheckErrors("""{ val name = NonBlankString("Acme"); Company.Name(name) }"""),
          """for example Company.Name(NonBlankString("Acme")). If it is not known at compile time, use Company.Name.from.""",
          "Company.Name of a val",
        ),
        mentions(
          typeCheckErrors("""{ val city = NonBlankString("Sydney"); Company.City(city) }"""),
          """for example Company.City(NonBlankString("Sydney")). If it is not known at compile time, use Company.City.from.""",
          "Company.City of a val",
        ),
        mentions(
          typeCheckErrors("""{ val use = NonBlankString("Backend"); Company.ScalaUse(use) }"""),
          """for example Company.ScalaUse(NonBlankString("Backend services")). If it is not known at compile time, use Company.ScalaUse.from.""",
          "Company.ScalaUse of a val",
        ),
      )
    )

  def invalidLiteralErrors: Result =
    Result.all(
      List(
        mentions(
          typeCheckErrors("""Country.Code("zz")"""),
          "It must be an ISO 3166-1 alpha-2 country code in lower case, for example `au`.",
          "Country.Code zz",
        ),
        mentions(
          typeCheckErrors("""Country.Name(NonBlankString(" Australia"))"""),
          s"It must be ${Text.Expected}.",
          "Country.Name with a space",
        ),
        mentions(
          typeCheckErrors("""Company.Name(NonBlankString("Acme "))"""),
          s"It must be ${Text.Expected}.",
          "Company.Name with a space",
        ),
        mentions(
          typeCheckErrors("""Company.City(NonBlankString("\tSydney"))"""),
          s"It must be ${Text.Expected}.",
          "Company.City with a tab",
        ),
        mentions(
          typeCheckErrors("""Company.ScalaUse(NonBlankString("Backend\n"))"""),
          s"It must be ${Text.Expected}.",
          "Company.ScalaUse with a line break",
        ),
      )
    )
}
