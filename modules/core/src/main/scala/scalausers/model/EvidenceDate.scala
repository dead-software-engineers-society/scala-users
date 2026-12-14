package scalausers.model

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import extras.render.Render
import extras.render.syntax.*
import io.circe.{Codec, Decoder, Encoder}
import refined4s.modules.cats.derivation.{CatsEqShow, CatsOrder}
import refined4s.modules.extras.derivation.*
import refined4s.modules.extras.derivation.types.all.given
import refined4s.syntax.*
import refined4s.types.all.{Month as RMonth, *}
import refined4s.{InlinedRefined, Newtype}

/** The date of the evidence: a year, or a year with a month. */
enum EvidenceDate derives Eq {
  case OfYear(year: EvidenceDate.Year)
  case OfYearMonth(year: EvidenceDate.Year, month: EvidenceDate.Month)
}
object EvidenceDate {

  def ofYear(year: EvidenceDate.Year): EvidenceDate = EvidenceDate.OfYear(year)

  def ofYearMonth(year: EvidenceDate.Year, month: EvidenceDate.Month): EvidenceDate =
    EvidenceDate.OfYearMonth(year, month)

  /** The year of an evidence date, from [[EvidenceDate.FirstYear]] to [[EvidenceDate.LastYear]]. */
  type Year = Year.Type
  object Year extends InlinedRefined[Int], CatsEqShow[Int], CatsOrder[Int], ExtrasRender[Int] {

    override def invalidReason(a: Int): String =
      expectedMessage(s"a year from ${EvidenceDate.FirstYear.toString} to ${EvidenceDate.LastYear.toString}")

    override def predicate(a: Int): Boolean = a >= EvidenceDate.FirstYear && a <= EvidenceDate.LastYear

    override inline def inlinedExpectedValue =
      s"a year from ${EvidenceDate.FirstYear.toString} to ${EvidenceDate.LastYear.toString}"

    override inline def inlinedPredicate(inline a: Int): Boolean =
      a >= EvidenceDate.FirstYear && a <= EvidenceDate.LastYear

  }

  /** The month of an evidence date, from 1 (January) to 12 (December). */
  type Month = Month.Type
  object Month extends Newtype[RMonth], CatsEqShow[RMonth], CatsOrder[RMonth], ExtrasRender[RMonth]

  /** The year of the first public release of Scala. No evidence is older. */
  inline val FirstYear = 2003
  inline val LastYear  = 2100

  private val MonthNames: Map[RMonth, String] =
    Map(
      RMonth(1)  -> "Jan",
      RMonth(2)  -> "Feb",
      RMonth(3)  -> "Mar",
      RMonth(4)  -> "Apr",
      RMonth(5)  -> "May",
      RMonth(6)  -> "Jun",
      RMonth(7)  -> "Jul",
      RMonth(8)  -> "Aug",
      RMonth(9)  -> "Sep",
      RMonth(10) -> "Oct",
      RMonth(11) -> "Nov",
      RMonth(12) -> "Dec"
    )

  private val YearPattern  = """(\d{4})""".r
  private val MonthPattern = """(\d{4})-(\d{2})""".r

  /** A year with no quotation marks in YAML is a number, so the decoder takes a string or a whole number. */
  given evidenceDateCodec: Codec[EvidenceDate] =
    Codec.from(
      Decoder[String].or(Decoder[Int].map(_.toString)).emap(EvidenceDate.from),
      Encoder[String].contramap(_.render),
    )

  /** Parses `yyyy` or `yyyy-MM`. */
  def from(raw: String): Either[String, EvidenceDate] = {
    val parsed = raw match {
      case YearPattern(year) =>
        year.toIntOption.flatMap(Year.from(_).toOption).map(EvidenceDate.OfYear.apply)
      case MonthPattern(year, month) =>
        for {
          y <- year.toIntOption.flatMap(Year.from(_).toOption)
          m <- month.toIntOption.flatMap(_.refinedNewtype[EvidenceDate.Month].toOption)
        } yield EvidenceDate.OfYearMonth(y, m)
      case _ =>
        none[EvidenceDate]
    }
    parsed.toRight(
      s"Invalid evidence date: [$raw]. It must be a year (yyyy) or a year with a month (yyyy-MM), from ${FirstYear.toString} to ${LastYear.toString}."
    )
  }

  /** The value in the data file: `yyyy` or `yyyy-MM`. */
  given renderEvidenceDate: Render[EvidenceDate] with {
    def render(evidenceDate: EvidenceDate): String = evidenceDate match {
      case EvidenceDate.OfYear(year) => year.render
      case EvidenceDate.OfYearMonth(year, month) =>
        render"$year-${if (month.toValue < 10) "0" else ""}$month"
    }
  }

  def year(date: EvidenceDate): Year = date match {
    case EvidenceDate.OfYear(year) => year
    case EvidenceDate.OfYearMonth(year, _) => year
  }

  /** The text on the page, for example `May 2024` or `2016`. */
  def label(date: EvidenceDate): String = date match {
    case EvidenceDate.OfYear(year) => year.render
    case EvidenceDate.OfYearMonth(year, month) =>
      render"${MonthNames.getOrElse(month.value, "")} $year".trim
  }

  /** By the year and then by the month. A year with no month is before the months of that year. */
  given ordering: Ordering[EvidenceDate] = Ordering.by {
    case EvidenceDate.OfYear(year) => (year.value, 0)
    case EvidenceDate.OfYearMonth(year, month) => (year.value, month.toValue)
  }
}
