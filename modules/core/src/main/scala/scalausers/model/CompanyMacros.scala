package scalausers.model

import refined4s.types.all.*

import scala.quoted.*

/** The checks of [[Company.Name]], [[Company.City]] and [[Company.ScalaUse]], at run time and at compile time.
  *
  * The inline predicates of these types call these macros, which run [[TextMacros.isValid]] on the string literal
  * while the code compiles. A macro must be in a different file from the code that calls it.
  */
private[model] object CompanyMacros {

  /** A non-blank text with no white space at the start or at the end, for example `Acme`. */
  def isValidText(a: String): Boolean = TextMacros.isValid(a)

  def isValidNameLiteral(nameExpr: Expr[NonBlankString])(using Quotes): Expr[Boolean] =
    TextMacros.isValidLiteral(nameExpr, "Company.Name", "Acme")

  def isValidCityLiteral(cityExpr: Expr[NonBlankString])(using Quotes): Expr[Boolean] =
    TextMacros.isValidLiteral(cityExpr, "Company.City", "Sydney")

  def isValidScalaUseLiteral(useExpr: Expr[NonBlankString])(using Quotes): Expr[Boolean] =
    TextMacros.isValidLiteral(useExpr, "Company.ScalaUse", "Backend services")
}
