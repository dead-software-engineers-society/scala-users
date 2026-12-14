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

private[model] object Text {

  /** No white space at the start or at the end. [[NonBlankString]] already makes sure that the text is not empty. */
  def isTrimmed(a: NonBlankString): Boolean =
    !a.value.charAt(0).isWhitespace && !a.value.charAt(a.value.length - 1).isWhitespace

  val Expected: String = "a text that has no white space at the start or at the end"
}
