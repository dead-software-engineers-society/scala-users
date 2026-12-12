package scalausers.view

import scalausers.app.Msg
import scalausers.directory.{CompanyGroup, Listing}
import scalausers.model.*
import scalausers.router.Route
import tyrian.*
import tyrian.Html.*

/** The cards of the companies. */
object CardsView {

  /** The level of the heading of a company: `h3`, or `h4` in a group that has an `h3`. */
  enum NameLevel {
    case Three
    case Four
  }

  def evidenceLabel(evidence: Evidence): String =
    s"${EvidenceType.label(evidence.kind)}, ${EvidenceDate.label(evidence.date)}"

  def card(catalog: Catalog, level: NameLevel)(company: Company): Html[Msg] = {
    val countryName = catalog.country(company.country).fold(company.country.value.toUpperCase)(_.name.value.value)
    val name        = level match {
      case NameLevel.Three => h3(cls := "card-name")(text(company.name.value.value))
      case NameLevel.Four => h4(cls := "card-name")(text(company.name.value.value))
    }
    li(cls := "card")(
      div(cls := "meta")(
        Ui.flag(company.country),
        span(cls := "place")(
          text(s"${company.city.value.value}, "),
          a(href := Route.render(Route.CountryOf(company.country)))(text(countryName)),
        ),
        Ui.status(company.status),
      ),
      name,
      p(cls := "use")(text(company.use.value.value)),
      p(cls := "ev")(
        Ui.externalLink(
          "ev-link",
          company.evidence.url.value.value,
          List(text(evidenceLabel(company.evidence)), Icons.external(13)),
          s"evidence for ${company.name.value.value}",
        )
      ),
    )
  }

  private def group(catalog: Catalog)(group: CompanyGroup): Html[Msg] =
    section(cls := "group")(
      h3(cls := "group-title")(
        Ui.leader(
          group.route,
          group.country.map(country => Ui.flag(country.code)).toList ++ List(span(cls := "name")(text(group.title))),
          group.companies.length,
        )
      ),
      ul(cls := "cards")(group.companies.map(card(catalog, NameLevel.Four))),
    )

  def listing(catalog: Catalog, listing: Listing): List[Html[Msg]] = listing match {
    case Listing.Flat(companies) =>
      List(section(cls := "group")(ul(cls := "cards")(companies.map(card(catalog, NameLevel.Three)))))
    case Listing.Grouped(groups) =>
      groups.map(group(catalog))
  }
}
