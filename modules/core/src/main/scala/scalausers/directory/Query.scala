package scalausers.directory

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import scalausers.model.{CompanyLocation, Country, EvidenceType, Status}

/** What the visitor typed in the search box and chose in the filters. `None` is "all". */
final case class Query(text: String, status: Option[Status], evidence: Option[EvidenceType]) derives Eq

object Query {

  val empty: Query = Query("", none[Status], none[EvidenceType])

  /** True when the search box has at least one word. */
  def hasText(query: Query): Boolean = Search.words(query.text).nonEmpty

  def isEmpty(query: Query): Boolean =
    !hasText(query) && query.status.isEmpty && query.evidence.isEmpty

  /** The text in which the search looks: the name, the city and the country of the location, and the use and the
    * kind of evidence of the Scala work that the card shows.
    */
  private def searchText(entry: CompanyLocation, country: Country): String =
    Search.fold(
      (List(entry.company.name.value.value) ++
        entry.location.city.map(_.value.value).toList ++
        List(country.name.value.value) ++
        entry.work.toList.flatMap {
          case (_, work) => List(work.use.value.value, EvidenceType.label(work.evidence.kind))
        })
        .mkString(" ")
    )

  /** True when the card shows the chosen status (see [[CompanyLocation.status]]), its Scala work has the chosen kind
    * of evidence, and the text of the
    * card has each word of the search text. `country` is the country of the location.
    */
  def matches(query: Query, entry: CompanyLocation, country: Country): Boolean = {
    val work            = entry.work.map(_._2)
    val statusMatches   = query.status.forall(status => entry.status.contains(status))
    val evidenceMatches = query.evidence.forall(kind => work.exists(_.evidence.kind === kind))
    val words           = Search.words(query.text)
    statusMatches && evidenceMatches && (words.isEmpty || {
      val text = searchText(entry, country)
      words.forall(text.contains)
    })
  }
}
