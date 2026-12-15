package scalausers.model

import refined4s.types.all.*

import scala.quoted.*

/** The checks of [[Company.Name]], [[Company.City]], [[Company.ScalaUse]] and [[Company.Slug]], at run time and at
  * compile time.
  *
  * The inline predicates of these types call these macros, which run the check on the string literal while the code
  * compiles. A macro must be in a different file from the code that calls it.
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

  /** Groups of lower-case letters and digits, with one `-` between 2 groups, for example `x-twitter`. */
  private val SlugPattern = "[a-z0-9]+(-[a-z0-9]+)*".r

  def isValidSlug(a: String): Boolean = SlugPattern.matches(a)

  def isValidSlugLiteral(slugExpr: Expr[String])(using Quotes): Expr[Boolean] =
    slugExpr.value match {
      case Some(slug) =>
        Expr(isValidSlug(slug))
      case None =>
        quotes
          .reflect
          .report
          .error(
            "The argument of Company.Slug.apply must be a string literal. " +
              "If it is not known at compile time, use Company.Slug.from.",
            slugExpr,
          )
        Expr(false)
    }
}
