package scalausers.model

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import io.circe.Codec

/** How new the evidence of a company is, or that the company is closed. */
enum Status derives Eq {

  /** The evidence is from [[Status.FirstActiveYear]] or later. */
  case Active

  /** The newest evidence is older than [[Status.FirstActiveYear]]. */
  case OldEvidence

  /** The company does not exist any more (see [[Company.closed]]). The status of a Scala work in the data cannot be
    * `closed`, because [[Status.ofDate]] never gives it.
    */
  case Closed
}

object Status {

  val all: List[Status] = List(Status.Active, Status.OldEvidence, Status.Closed)

  /** Evidence from this year or later gives the status [[Status.Active]]. */
  val FirstActiveYear: Int = 2022

  given statusCodec: Codec[Status] = slugCodec("status", Status.all)(Status.slug, Status.fromSlug)

  /** The status that an evidence date gives. The status of each company in the data file must agree with it. */
  def ofDate(date: EvidenceDate): Status =
    if (EvidenceDate.year(date).value >= FirstActiveYear) Status.Active else Status.OldEvidence

  /** The value in the data file. */
  def slug(status: Status): String = status match {
    case Status.Active => "active"
    case Status.OldEvidence => "old-evidence"
    case Status.Closed => "closed"
  }

  def fromSlug(slug: String): Option[Status] = all.find(status => Status.slug(status) === slug)

  def label(status: Status): String = status match {
    case Status.Active => "Active"
    case Status.OldEvidence => "Old evidence"
    case Status.Closed => "Closed"
  }
}
