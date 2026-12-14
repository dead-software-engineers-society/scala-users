package scalausers.model

import cats.syntax.all.*
import refined4s.*
import refined4s.modules.cats.derivation.*
import refined4s.modules.circe.derivation.*
import refined4s.modules.circe.derivation.types.all.given
import refined4s.modules.extras.derivation.*
import refined4s.modules.extras.derivation.types.all.given
import refined4s.types.all.*

/** A URI that uses `https` and has a host with a dot, for example `https://example.org/a`. */
type HttpsUrl = HttpsUrl.Type
object HttpsUrl extends Refined[Uri], CirceRefinedCodec[Uri], CatsEqShow[Uri], ExtrasRender[Uri] {

  override def invalidReason(a: Uri): String =
    expectedMessage("a URI that starts with https:// and has a host with a dot")

  /** The labels of the host are the parts between the dots. Each one must have at least one character. */
  override def predicate(a: Uri): Boolean = {
    val uri = a.toURI
    Option(uri.getScheme).exists(_ === "https") &&
    Option(uri.getHost).exists { host =>
      val labels = host.split('.').toList
      labels.length >= 2 && labels.forall(_.nonEmpty) && !host.endsWith(".")
    }
  }
}

/** The rule of the text types, such as [[Country.Name]] and [[Company.Name]].
  *
  * The object is public because `Expected` must be. The `inlinedExpectedValue` of each text type is expanded where
  * `apply` is called, which can be outside `scalausers.model`. If `Text` were `private[model]`, the compiler would read
  * `Expected` through an accessor, not as a constant, and refined4s could not put it in the compile error.
  */
object Text {

  /** No white space at the start or at the end. */
  private[model] def isTrimmed(value: String): Boolean =
    !value.charAt(0).isWhitespace && !value.charAt(value.length - 1).isWhitespace

  /** An `inline val`, so that the `inlinedExpectedValue` of an `InlinedRefined` type can use it as a constant. */
  inline val Expected = "a text that has no white space at the start or at the end"
}
