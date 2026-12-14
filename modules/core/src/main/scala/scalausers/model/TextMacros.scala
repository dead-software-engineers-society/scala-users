package scalausers.model

import refined4s.types.all.*

import scala.quoted.*

/** The check of a text type such as [[Country.Name]] or [[Company.Name]], at run time and at compile time.
  *
  * Each text type is an `InlinedRefined[NonBlankString]`, and its inline predicate calls [[isValidLiteral]] through
  * the macros of its owner, [[CountryMacros]] or [[CompanyMacros]]. A macro must be in a different file from the code
  * that calls it.
  */
private[model] object TextMacros {

  /** A non-blank text with no white space at the start or at the end, for example `Australia`. */
  def isValid(a: String): Boolean = NonBlankString.predicate(a) && Text.isTrimmed(a)

  /** Checks the string literal in `NonBlankString("...")` while the code compiles.
    *
    * `NonBlankString.apply` is inline, so the argument can come here as the call `NonBlankString.apply("...")` or as
    * its expansion, a cast of `"..."` to `NonBlankString` (`asInstanceOf`, or `$asInstanceOf$` that the compiler
    * adds). This finds the literal in both forms. Any other argument, for example a `val`, is not known at compile
    * time, so it is an error.
    *
    * @param typeName
    *   the name of the text type in the error message, for example `Country.Name`
    * @param example
    *   a valid text for the error message, for example `Australia`
    */
  def isValidLiteral(textExpr: Expr[NonBlankString], typeName: String, example: String)(using Quotes): Expr[Boolean] = {
    import quotes.reflect.*

    @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
    def literalIn(term: Term): Option[String] = term match {
      case Literal(StringConstant(text)) => Some(text)
      case Inlined(_, _, inner) => literalIn(inner)
      case Block(_, inner) => literalIn(inner)
      case Typed(inner, _) => literalIn(inner)
      case TypeApply(Select(inner, "asInstanceOf" | "$asInstanceOf$"), _) => literalIn(inner)
      case Apply(Select(owner, "apply"), List(argument)) if owner.tpe <:< TypeRepr.of[NonBlankString.type] =>
        literalIn(argument)
      case _ => None
    }

    literalIn(textExpr.asTerm) match {
      case Some(text) =>
        Expr(isValid(text))
      case None =>
        report.error(
          s"The argument of $typeName.apply must be NonBlankString with a string literal, " +
            s"""for example $typeName(NonBlankString("$example")). """ +
            s"If it is not known at compile time, use $typeName.from.",
          textExpr,
        )
        Expr(false)
    }
  }
}
