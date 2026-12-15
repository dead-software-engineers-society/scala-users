package scalausers.view

import cats.syntax.all.*
import refined4s.types.all.*
import scalausers.app.Msg
import scalausers.model.{Country, Status}
import scalausers.router.Route
import scalausers.site.Site
import tyrian.*
import tyrian.Html.*

/** Small parts that more than one view uses. */
object Ui {

  /** Text for screen readers only. */
  def hidden(value: String): Html[Nothing] = span(cls := "vh")(text(value))

  /** `1 company`, `2 companies`. */
  def counted(count: Int, singular: String, plural: String): String =
    s"${count.toString} ${if (count === 1) singular else plural}"

  def companies(count: Int): String = counted(count, "company", "companies")

  def countries(count: Int): String = counted(count, "country", "countries")

  /** The flag is decoration: the name of the country is always next to it, so the image has no text. */
  def flag(code: Country.Code): Html[Nothing] =
    img(
      cls := "flag",
      src := Site.flagPath(code),
      alt := "",
      attribute("width", "20"),
      attribute("height", "15"),
      attribute("loading", "lazy"),
    )

  /** `aria-current="page"` on the link of the page that shows. */
  def current(isCurrent: Boolean): List[Attr[Nothing]] =
    if (isCurrent) List(attribute("aria-current", "page")) else Nil

  /** A line of an index: a name, a dotted line and a count, as in the index of an atlas. */
  def leader(route: Route, label: List[Elem[Msg]], count: Int): Html[Msg] =
    a(cls := "leader", href := Route.render(route))(
      label ++ List(
        span(cls := "dots", attribute("aria-hidden", "true"))(),
        span(cls := "num")(text(count.toString)),
      )
    )

  /** The status as a mark and a text, so that the color is not the only sign. */
  def status(value: Status): Html[Nothing] = {
    val mark = value match {
      case Status.Active => "dot active"
      case Status.OldEvidence => "dot old"
      case Status.Closed => "dot closed"
    }
    span(cls := "status")(
      span(cls := mark, attribute("aria-hidden", "true"))(),
      hidden("Status: "),
      text(Status.label(value)),
    )
  }

  /** A link to another site. It opens in a new tab, and says so to a screen reader. */
  def externalLink(className: String, address: Uri, label: List[Elem[Msg]], spoken: String): Html[Msg] =
    externalLinkWith(className, address, label, spoken, Nil)

  /** [[externalLink]] with more attributes, for example a click handler. */
  def externalLinkWith(
    className: String,
    address: Uri,
    label: List[Elem[Msg]],
    spoken: String,
    more: List[Attr[Msg]],
  ): Html[Msg] =
    a(List(cls := className, href := address.value, target := "_blank", rel := "noopener noreferrer") ++ more)(
      label ++ List(hidden(s" ($spoken, opens in a new tab)"))
    )
}
