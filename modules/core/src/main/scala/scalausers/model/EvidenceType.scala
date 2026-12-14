package scalausers.model

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import io.circe.Codec
import scalausers.data.CatalogCodecs

/** The kinds of first-party evidence that the site accepts. */
enum EvidenceType derives Eq {

  /** A post on the engineering blog of the company. */
  case EngineeringBlog

  /** A GitHub organization or repository of the company. */
  case OpenSource

  /** A job ad on the job board of the company. */
  case JobAd

  /** The careers page of the company. */
  case CareersPage

  /** A conference talk by people of the company. */
  case Talk

  /** A case study by a vendor. */
  case CaseStudy

  /** The official adopter list of ZIO or of Typelevel Cats. */
  case AdopterList
}

object EvidenceType {

  val all: List[EvidenceType] = List(
    EvidenceType.EngineeringBlog,
    EvidenceType.OpenSource,
    EvidenceType.JobAd,
    EvidenceType.CareersPage,
    EvidenceType.Talk,
    EvidenceType.CaseStudy,
    EvidenceType.AdopterList,
  )

  given evidenceTypeCodec: Codec[EvidenceType] =
    CatalogCodecs.slugCodec("evidence type", EvidenceType.all)(EvidenceType.slug, EvidenceType.fromSlug)

  def label(kind: EvidenceType): String = kind match {
    case EvidenceType.EngineeringBlog => "Engineering blog"
    case EvidenceType.OpenSource => "Open source"
    case EvidenceType.JobAd => "Job ad"
    case EvidenceType.CareersPage => "Careers page"
    case EvidenceType.Talk => "Talk"
    case EvidenceType.CaseStudy => "Case study"
    case EvidenceType.AdopterList => "Adopter list"
  }

  /** The value in the data file, for example `engineering-blog`. */
  def slug(kind: EvidenceType): String = label(kind).toLowerCase.replace(' ', '-')

  def fromSlug(slug: String): Option[EvidenceType] = all.find(kind => EvidenceType.slug(kind) === slug)
}
