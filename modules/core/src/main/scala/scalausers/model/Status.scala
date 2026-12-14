package scalausers.model

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import io.circe.Codec
import scalausers.data.CatalogCodecs

/** How new the evidence of a company is. */
enum Status derives Eq {

  /** The evidence is from [[Status.FirstActiveYear]] or later. */
  case Active

  /** The newest evidence is older than [[Status.FirstActiveYear]]. */
  case OldEvidence
}

object Status {

  val all: List[Status] = List(Status.Active, Status.OldEvidence)

  /** Evidence from this year or later gives the status [[Status.Active]]. */
  val FirstActiveYear: Int = 2022

  given statusCodec: Codec[Status] = CatalogCodecs.slugCodec("status", Status.all)(Status.slug, Status.fromSlug)

  /** The status that an evidence date gives. The status of each company in the data file must agree with it. */
  def ofDate(date: EvidenceDate): Status =
    if (EvidenceDate.year(date).value >= FirstActiveYear) Status.Active else Status.OldEvidence

  /** The value in the data file. */
  def slug(status: Status): String = status match {
    case Status.Active => "active"
    case Status.OldEvidence => "old-evidence"
  }

  def fromSlug(slug: String): Option[Status] = all.find(status => Status.slug(status) === slug)

  def label(status: Status): String = status match {
    case Status.Active => "Active"
    case Status.OldEvidence => "Old evidence"
  }
}
