package scalausers.view

import cats.syntax.all.*
import scalausers.app.Msg
import scalausers.directory.Query
import scalausers.model.{EvidenceType, Status}
import tyrian.*
import tyrian.Html.*

/** The search box and the filters. */
object FiltersView {

  enum SearchSize {

    /** In the heading of the page of all companies. */
    case Large

    /** In the filter bar of the other pages. */
    case Small
  }

  def search(query: Query, size: SearchSize): Html[Msg] = {
    val (className, hint, iconSize) = size match {
      case SearchSize.Large => ("search", "Search a company, a city or a country", 18)
      case SearchSize.Small => ("search inline-search", "Search", 16)
    }
    label(cls := className)(
      Ui.hidden("Search companies"),
      Icons.search(iconSize),
      input(
        tpe := "search",
        id := Ids.Search,
        placeholder := hint,
        value := query.text,
        autoComplete := "off",
        onInput(Msg.SearchChanged.apply),
      ),
    )
  }

  private def statusButton(query: Query)(status: Option[Status]): Html[Msg] = {
    val pressed = query.status === status
    val content = status match {
      case Some(Status.Active) =>
        List[Elem[Msg]](
          span(cls := "dot active", attribute("aria-hidden", "true"))(),
          text(Status.label(Status.Active))
        )
      case Some(Status.OldEvidence) =>
        List[Elem[Msg]](
          span(cls := "dot old", attribute("aria-hidden", "true"))(),
          text(Status.label(Status.OldEvidence))
        )
      case Some(Status.Closed) =>
        List[Elem[Msg]](
          span(cls := "dot closed", attribute("aria-hidden", "true"))(),
          text(Status.label(Status.Closed))
        )
      case None =>
        List[Elem[Msg]](text("All"))
    }
    button(tpe := "button", attribute("aria-pressed", pressed.toString), onClick(Msg.StatusChosen(status)))(content)
  }

  private val AllTypes: String = "all"

  private def evidenceSelect(query: Query): Html[Msg] = {
    def choice(key: String, name: String, isSelected: Boolean): Html[Msg] =
      option(List(attribute("value", key)) ++ (if (isSelected) List(attribute("selected", "selected")) else Nil))(
        text(name)
      )
    label(cls := "field")(
      text("Evidence "),
      select(onChange(key => Msg.EvidenceChosen(EvidenceType.fromSlug(key))))(
        choice(AllTypes, "All types", query.evidence.isEmpty) ::
          EvidenceType
            .all
            .map(kind => choice(EvidenceType.slug(kind), EvidenceType.label(kind), query.evidence.exists(_ === kind)))
      ),
    )
  }

  /** `shown` companies match the search and the filters, out of `total` companies of the page. */
  def countText(query: Query, shown: Int, total: Int): String =
    if (Query.isEmpty(query)) Ui.companies(total) else s"${shown.toString} of ${Ui.companies(total)}"

  def bar(query: Query, shown: Int, total: Int, searchBox: Option[SearchSize]): Html[Msg] =
    div(cls := "bar")(
      List[Elem[Msg]](
        // A screen reader says the new count when the search or a filter changes.
        p(cls := "count", role := "status", attribute("aria-live", "polite"))(text(countText(query, shown, total)))
      ) ++ searchBox.map(size => search(query, size)).toList ++ List(
        div(cls := "seg", role := "group", attribute("aria-label", "Status"))(
          (none[Status] :: Status.all.map(_.some)).map(statusButton(query))
        ),
        evidenceSelect(query),
      )
    )
}
