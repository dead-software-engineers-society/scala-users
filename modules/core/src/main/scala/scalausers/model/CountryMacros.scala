package scalausers.model

import refined4s.types.all.*

import scala.quoted.*

/** The checks of [[Country.Code]] and [[Country.Name]], at run time and at compile time.
  *
  * An inline predicate cannot call a method such as `Set.contains`, because the compiler cannot reduce it to a
  * constant. So [[Country.Code.inlinedPredicate]] and [[Country.Name.inlinedPredicate]] call macros that run
  * [[isValidCode]] and [[TextMacros.isValid]] on the string literal while the code compiles. A macro must be in a different
  * file from the code that calls it.
  */
private[model] object CountryMacros {

  /** An ISO 3166-1 alpha-2 code in lower case, for example `au`. */
  def isValidCode(a: String): Boolean = IsoCountryCodes.All.contains(a)

  def isValidCodeLiteral(codeExpr: Expr[String])(using Quotes): Expr[Boolean] =
    codeExpr.value match {
      case Some(code) =>
        Expr(isValidCode(code))
      case None =>
        quotes
          .reflect
          .report
          .error(
            "The argument of Country.Code.apply must be a string literal. " +
              "If it is not known at compile time, use Country.Code.from.",
            codeExpr,
          )
        Expr(false)
    }

  /** A non-blank text with no white space at the start or at the end, for example `Australia`. */
  def isValidName(a: String): Boolean = TextMacros.isValid(a)

  def isValidNameLiteral(nameExpr: Expr[NonBlankString])(using Quotes): Expr[Boolean] =
    TextMacros.isValidLiteral(nameExpr, "Country.Name", "Australia")
}
