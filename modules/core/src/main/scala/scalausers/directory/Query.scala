package scalausers.directory

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import scalausers.model.{Company, Country, EvidenceType, Status}

/** What the visitor typed in the search box and chose in the filters. `None` is "all". */
final case class Query(text: String, status: Option[Status], evidence: Option[EvidenceType]) derives Eq

object Query {

  val empty: Query = Query("", none[Status], none[EvidenceType])

  /** True when the search box has at least one word. */
  def hasText(query: Query): Boolean = Search.words(query.text).nonEmpty

  def isEmpty(query: Query): Boolean =
    !hasText(query) && query.status.isEmpty && query.evidence.isEmpty

  /** The text in which the search looks: the name, the city, the country, the use and the kind of evidence. */
  private def searchText(company: Company, country: Country): String =
    Search.fold(
      List(
        company.name.value.value,
        company.city.value.value,
        country.name.value.value,
        company.use.value.value,
        EvidenceType.label(company.evidence.kind),
      ).mkString(" ")
    )

  /** True when the company has the chosen status and kind of evidence, and its text has each word of the search text. */
  def matches(query: Query, company: Company, country: Country): Boolean = {
    val statusMatches   = query.status.forall(_ === company.status)
    val evidenceMatches = query.evidence.forall(_ === company.evidence.kind)
    val words           = Search.words(query.text)
    statusMatches && evidenceMatches && (words.isEmpty || {
      val text = searchText(company, country)
      words.forall(text.contains)
    })
  }
}
