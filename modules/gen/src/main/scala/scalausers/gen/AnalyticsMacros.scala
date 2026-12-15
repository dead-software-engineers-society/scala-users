package scalausers.gen

import scala.quoted.*

/** The check of [[Analytics.MeasurementId]], at run time and at compile time.
  *
  * The inline predicate of the type calls [[isValidLiteral]], which runs the check on the string literal while the
  * code compiles. A macro must be in a different file from the code that calls it.
  */
private[gen] object AnalyticsMacros {

  /** `G-` and then upper-case letters and digits, for example `G-ABC123`. */
  private val MeasurementIdPattern = "G-[A-Z0-9]+".r

  def isValid(a: String): Boolean = MeasurementIdPattern.matches(a)

  def isValidLiteral(idExpr: Expr[String])(using Quotes): Expr[Boolean] =
    idExpr.value match {
      case Some(id) =>
        Expr(isValid(id))
      case None =>
        quotes
          .reflect
          .report
          .error(
            "The argument of Analytics.MeasurementId.apply must be a string literal. " +
              "If it is not known at compile time, use Analytics.MeasurementId.from.",
            idExpr,
          )
        Expr(false)
    }
}
