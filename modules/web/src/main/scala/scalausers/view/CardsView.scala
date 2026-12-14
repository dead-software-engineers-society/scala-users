package scalausers.view

import cats.syntax.all.*
import extras.render.syntax.*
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

  private def countryName(catalog: Catalog, code: Country.Code): String =
    catalog.country(code).fold(code.render.toUpperCase)(_.name.render)

  private def countryLink(catalog: Catalog, code: Country.Code): Html[Msg] =
    a(href := Route.render(Route.CountryOf(code)))(text(countryName(catalog, code)))

  /** The card of a company in one of its locations. In an office, the card links the country of the headquarters.
    * When the location has no Scala work, the card shows the first work of the company and the country of that work.
    * When the Scala team works in another city of the country, the card names it. A closed company has the status
    * "Closed".
    */
  def card(catalog: Catalog, level: NameLevel)(entry: CompanyLocation): Html[Msg] = {
    val company                       = entry.company
    val location                      = entry.location
    val work                          = entry.work
    val name                          = level match {
      case NameLevel.Three => h3(cls := "card-name")(text(company.name.render))
      case NameLevel.Four => h4(cls := "card-name")(text(company.name.render))
    }
    val headquarters: List[Html[Msg]] =
      Option
        .when(!location.isHeadquarters)(
          p(cls := "hq")(
            text("Headquarters: "),
            Ui.flag(company.headquarters.country),
            countryLink(catalog, company.headquarters.country),
          )
        )
        .toList
    val scala: List[Html[Msg]]        = work.toList.flatMap {
      case (code, found) =>
        val from: Option[Html[Msg]] =
          if (code =!= location.country)
            p(cls := "work-from")(
              text("Scala work in "),
              text(found.city.fold("")(city => s"${city.render}, ")),
              countryLink(catalog, code),
            ).some
          else found.city.map(city => p(cls := "work-from")(text(s"Scala team in ${city.render}")))
        from.toList ++ List(
          p(cls := "use")(text(found.use.render)),
          p(cls := "ev")(
            Ui.externalLink(
              "ev-link",
              found.evidence.url.value,
              List(text(evidenceLabel(found.evidence)), Icons.external(13)),
              s"evidence for ${company.name.render}",
            )
          ),
        )
    }
    li(cls := "card")(
      List[Html[Msg]](
        div(cls := "meta")(
          List[Html[Msg]](
            Ui.flag(location.country),
            span(cls := "place")(
              location.city.toList.map(city => text(s"${city.render}, ")) :+ countryLink(catalog, location.country)
            ),
          ) ++ entry.status.map(Ui.status).toList
        ),
        name,
      ) ++ headquarters ++ scala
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
