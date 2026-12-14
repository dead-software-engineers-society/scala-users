package scalausers.model

import hedgehog.*
import hedgehog.runner.*
import refined4s.types.all.*
import scalausers.Gens

object EvidenceDateSpec extends Properties {

  override def tests: List[Test] = List(
    property("from(render(date)) gives the date back", roundTrip),
    example("a year and a year with a month parse", parseExamples),
    example("a text that is not a year or a year with a month does not parse", invalid),
    example("the label has the short name of the month", labels),
    property("year gives the year of the date", yearOf),
    property("dates sort by year and then by month, and a year alone is before its months", ordering),
  )

  def roundTrip: Property =
    for {
      date <- Gens.genEvidenceDate.log("date")
    } yield EvidenceDate.from(EvidenceDate.render(date)) ==== Right(date)

  def parseExamples: Result =
    Result.all(
      List(
        EvidenceDate.from("2024") ==== Right(EvidenceDate.OfYear(EvidenceDate.EvidenceYear.unsafeFrom(2024))),
        EvidenceDate.from("2024-05") ==== Right(
          EvidenceDate.OfMonth(EvidenceDate.EvidenceYear.unsafeFrom(2024), EvidenceDate.EvidenceMonth(Month(5)))
        ),
        EvidenceDate.from("2016-12") ==== Right(
          EvidenceDate.OfMonth(EvidenceDate.EvidenceYear.unsafeFrom(2016), EvidenceDate.EvidenceMonth(Month(12)))
        ),
        EvidenceDate.render(
          EvidenceDate.OfMonth(EvidenceDate.EvidenceYear.unsafeFrom(2024), EvidenceDate.EvidenceMonth(Month(5)))
        ) ==== "2024-05",
        EvidenceDate.render(EvidenceDate.OfYear(EvidenceDate.EvidenceYear.unsafeFrom(2019))) ==== "2019",
      )
    )

  def invalid: Result =
    Result.all(
      List(
        "",
        "24",
        "2024-5",
        "2024-00",
        "2024-13",
        "2024-05-01",
        "May 2024",
        "1999",
        "2002-12",
        "2101",
        "20x4",
        " 2024"
      )
        .map(raw => Result.assert(EvidenceDate.from(raw).isLeft).log(raw))
    )

  def labels: Result =
    Result.all(
      List(
        EvidenceDate.label(
          EvidenceDate.OfMonth(EvidenceDate.EvidenceYear.unsafeFrom(2024), EvidenceDate.EvidenceMonth(Month(1)))
        ) ==== "Jan 2024",
        EvidenceDate.label(
          EvidenceDate.OfMonth(EvidenceDate.EvidenceYear.unsafeFrom(2018), EvidenceDate.EvidenceMonth(Month(9)))
        ) ==== "Sep 2018",
        EvidenceDate.label(
          EvidenceDate.OfMonth(EvidenceDate.EvidenceYear.unsafeFrom(2026), EvidenceDate.EvidenceMonth(Month(12)))
        ) ==== "Dec 2026",
        EvidenceDate.label(EvidenceDate.OfYear(EvidenceDate.EvidenceYear.unsafeFrom(2016))) ==== "2016",
      )
    )

  def yearOf: Property =
    for {
      year  <- Gens.genYear.log("year")
      month <- Gens.genMonth.log("month")
    } yield Result.all(
      List(
        EvidenceDate.year(EvidenceDate.OfYear(year)) ==== year,
        EvidenceDate.year(EvidenceDate.OfMonth(year, month)) ==== year,
      )
    )

  def ordering: Property =
    for {
      a <- Gens.genEvidenceDate.log("a")
      b <- Gens.genEvidenceDate.log("b")
    } yield {
      def key(date: EvidenceDate): (Int, Int) = date match {
        case EvidenceDate.OfYear(year) => (year.value, 0)
        case EvidenceDate.OfMonth(year, month) => (year.value, month.toValue)
      }
      val expected                            = Ordering[(Int, Int)].compare(key(a), key(b))
      Integer.signum(EvidenceDate.ordering.compare(a, b)) ==== Integer.signum(expected)
    }
}
