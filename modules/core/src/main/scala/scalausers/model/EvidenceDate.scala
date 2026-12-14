package scalausers.model

import cats.Eq
import cats.derived.*
import cats.syntax.all.*

/** The date of the evidence: a year, or a year with a month. */
enum EvidenceDate derives Eq {
  case OfYear(year: EvidenceYear)
  case OfMonth(year: EvidenceYear, month: EvidenceMonth)
}

object EvidenceDate {

  /** The year of the first public release of Scala. No evidence is older. */
  val FirstYear: Int = 2003
  val LastYear: Int  = 2100

  private val MonthNames: Vector[String] =
    Vector("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")

  private val YearPattern  = """(\d{4})""".r
  private val MonthPattern = """(\d{4})-(\d{2})""".r

  /** Parses `yyyy` or `yyyy-MM`. */
  def from(raw: String): Either[String, EvidenceDate] = {
    val parsed = raw match {
      case YearPattern(year) =>
        year.toIntOption.flatMap(EvidenceYear.from(_).toOption).map(EvidenceDate.OfYear.apply)
      case MonthPattern(year, month) =>
        for {
          y <- year.toIntOption.flatMap(EvidenceYear.from(_).toOption)
          m <- month.toIntOption.flatMap(EvidenceMonth.from(_).toOption)
        } yield EvidenceDate.OfMonth(y, m)
      case _ =>
        none[EvidenceDate]
    }
    parsed.toRight(
      s"Invalid evidence date: [$raw]. It must be a year (yyyy) or a year with a month (yyyy-MM), from ${FirstYear.toString} to ${LastYear.toString}."
    )
  }

  /** The value in the data file: `yyyy` or `yyyy-MM`. */
  def render(date: EvidenceDate): String = date match {
    case EvidenceDate.OfYear(year) => year.value.toString
    case EvidenceDate.OfMonth(year, month) =>
      s"${year.value.toString}-${if (month.value < 10) "0" else ""}${month.value.toString}"
  }

  def year(date: EvidenceDate): EvidenceYear = date match {
    case EvidenceDate.OfYear(year) => year
    case EvidenceDate.OfMonth(year, _) => year
  }

  /** The text on the page, for example `May 2024` or `2016`. */
  def label(date: EvidenceDate): String = date match {
    case EvidenceDate.OfYear(year) => year.value.toString
    case EvidenceDate.OfMonth(year, month) =>
      s"${MonthNames.lift(month.value - 1).getOrElse("")} ${year.value.toString}".trim
  }

  /** By the year and then by the month. A year with no month is before the months of that year. */
  given ordering: Ordering[EvidenceDate] = Ordering.by {
    case EvidenceDate.OfYear(year) => (year.value, 0)
    case EvidenceDate.OfMonth(year, month) => (year.value, month.value)
  }
}
