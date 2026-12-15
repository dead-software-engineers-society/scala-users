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

  /** Where the card shows. In a list of companies, the card of a headquarters with offices links the company page
    * ("Offices in N countries"), and the card of an office links the country of the headquarters. On the company page,
    * the card has neither line: the page shows the headquarters and the offices already.
    */
  enum CardPlace {
    case InList
    case OnCompanyPage
  }

  /** The most flags that the offices line shows. The line shows "+N" for the other offices. */
  val MaxOfficeFlags: Int = 8

  def officesText(count: Int): String = s"Offices in ${Ui.countries(count)}"

  /** "Offices in N countries" and the flags of the first [[MaxOfficeFlags]] offices, as one link to the company page.
    * The flags and "+N" are decoration, so a screen reader reads only the text and the name of the company.
    */
  private def offices(company: Company): Html[Msg] = {
    val count = company.offices.length
    val rest  = count - MaxOfficeFlags
    val flags = company.offices.take(MaxOfficeFlags).map(office => Ui.flag(office.country)) ++
      Option.when(rest > 0)(span(cls := "more")(text(s"+${rest.toString}"))).toList
    a(cls := "offices", href := Route.render(Route.CompanyOf(company.slug)))(
      span(cls := "offices-text")(text(officesText(count)), Ui.hidden(s" of ${company.name.render}")),
      span(cls := "offices-flags", attribute("aria-hidden", "true"))(flags),
    )
  }

  def evidenceLabel(evidence: Evidence): String =
    s"${EvidenceType.label(evidence.kind)}, ${EvidenceDate.label(evidence.date)}"

  private def countryName(catalog: Catalog, code: Country.Code): String =
    catalog.country(code).fold(code.render.toUpperCase)(_.name.render)

  private def countryLink(catalog: Catalog, code: Country.Code): Html[Msg] =
    a(href := Route.render(Route.CountryOf(code)))(text(countryName(catalog, code)))

  /** The card of a company in one of its locations. In an office, the card in a list links the country of the
    * headquarters.
    * When the location has no Scala work, the card shows the first work of the company and the country of that work.
    * When the Scala team works in another city of the country, the card names it. A closed company has the status
    * "Closed". In a list, the card of the headquarters of a company with offices links the company page (see
    * [[CardPlace]]).
    */
  def card(catalog: Catalog, level: NameLevel, place: CardPlace)(entry: CompanyLocation): Html[Msg] = {
    val company                       = entry.company
    val location                      = entry.location
    val work                          = entry.work
    val name                          = level match {
      case NameLevel.Three => h3(cls := "card-name")(text(company.name.render))
      case NameLevel.Four => h4(cls := "card-name")(text(company.name.render))
    }
    val inList                        = place match {
      case CardPlace.InList => true
      case CardPlace.OnCompanyPage => false
    }
    val headquarters: List[Html[Msg]] =
      Option
        .when(inList && !location.isHeadquarters)(
          p(cls := "hq")(
            text("Headquarters: "),
            Ui.flag(company.headquarters.country),
            countryLink(catalog, company.headquarters.country),
          )
        )
        .toList
    val officeLine: List[Html[Msg]]   =
      Option.when(inList && location.isHeadquarters && company.offices.nonEmpty)(offices(company)).toList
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
        from.toList ++ List(p(cls := "use")(text(found.use.render))) ++ officeLine ++ List(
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
      ul(cls := "cards")(group.companies.map(card(catalog, NameLevel.Four, CardPlace.InList))),
    )

  def listing(catalog: Catalog, listing: Listing): List[Html[Msg]] = listing match {
    case Listing.Flat(companies) =>
      List(section(cls := "group")(ul(cls := "cards")(companies.map(card(catalog, NameLevel.Three, CardPlace.InList)))))
    case Listing.Grouped(groups) =>
      groups.map(group(catalog))
  }
}
