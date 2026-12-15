package scalausers

import cats.syntax.all.*
import hedgehog.*
import refined4s.types.all.*
import scalausers.model.*

/** Generators of valid model values for the tests. */
object Gens {

  val genCountryCode: Gen[Country.Code] =
    Gen.elementUnsafe(IsoCountryCodes.All.toList.sorted).map(Country.Code.unsafeFrom)

  val genContinent: Gen[Continent] = Gen.elementUnsafe(Continent.all)

  val genStatus: Gen[Status] = Gen.elementUnsafe(Status.all)

  val genEvidenceType: Gen[EvidenceType] = Gen.elementUnsafe(EvidenceType.all)

  val genYear: Gen[EvidenceDate.Year] =
    Gen.int(Range.linear(EvidenceDate.FirstYear, EvidenceDate.LastYear)).map(EvidenceDate.Year.unsafeFrom)

  val genMonth: Gen[EvidenceDate.Month] =
    Gen.int(Range.linear(1, 12)).map(Month.unsafeFrom).map(EvidenceDate.Month(_))

  val genEvidenceDate: Gen[EvidenceDate] =
    Gen.choice1(
      genYear.map(EvidenceDate.OfYear.apply),
      for {
        year  <- genYear
        month <- genMonth
      } yield EvidenceDate.OfYearMonth(year, month),
    )

  /** Text with letters, digits and single spaces, and no space at the start or at the end. */
  def genWords(maxWords: Int): Gen[String] =
    Gen.string(Gen.alphaNum, Range.linear(1, 8)).list(Range.linear(1, maxWords)).map(_.mkString(" "))

  val genHttpsUrl: Gen[HttpsUrl] =
    for {
      host <- Gen.string(Gen.lower, Range.linear(1, 10))
      path <- Gen.string(Gen.alphaNum, Range.linear(0, 12))
    } yield HttpsUrl.unsafeFrom(Uri.unsafeFrom(s"https://$host.example.com/$path"))

  val genEvidence: Gen[Evidence] =
    for {
      url  <- genHttpsUrl
      kind <- genEvidenceType
      date <- genEvidenceDate
    } yield Evidence(url, kind, date)

  def genCity: Gen[Company.City] = genWords(2).map(city => Company.City.unsafeFrom(NonBlankString.unsafeFrom(city)))

  /** Scala work whose status agrees with its evidence date. */
  val genScalaWork: Gen[ScalaWork] =
    for {
      use      <- genWords(8)
      evidence <- genEvidence
      city     <- genCity.option
    } yield ScalaWork(
      Company.ScalaUse.unsafeFrom(NonBlankString.unsafeFrom(use)),
      evidence,
      Status.ofDate(evidence.date),
      city,
    )

  def genOffice(country: Country.Code): Gen[Location.Office] =
    for {
      city <- genCity.option
      work <- genScalaWork.option
    } yield Location.Office(country, city, work)

  /** A valid slug: 1 to 4 groups of lower-case letters and digits, with one `-` between 2 groups. */
  val genSlug: Gen[Company.Slug] =
    Gen
      .string(Gen.choice1(Gen.lower, Gen.digit), Range.linear(1, 8))
      .list(Range.linear(1, 4))
      .map(groups => Company.Slug.unsafeFrom(groups.mkString("-")))

  /** The slug of a test company: its name in lower case, with each run of other characters than letters and digits as
    * one `-`.
    */
  def slugOf(name: String): Company.Slug =
    Company.Slug.unsafeFrom(name.toLowerCase.replaceAll("[^a-z0-9]+", "-").stripPrefix("-").stripSuffix("-"))

  /** A company with its headquarters in `headquarters` and an office in each of `offices`. Each location can have
    * Scala work, and at least one has some. The company can be closed.
    */
  def genCompany(name: String, headquarters: Country.Code, offices: List[Country.Code]): Gen[Company] =
    for {
      city     <- genCity
      work     <- genScalaWork.option
      others   <- traverse(offices)(genOffice)
      fallback <- genScalaWork
      closed   <- genEvidenceDate.option
    } yield {
      val hasWork = work.isDefined || others.exists(_.work.isDefined)
      Company(
        Company.Name.unsafeFrom(NonBlankString.unsafeFrom(name)),
        slugOf(name),
        Location.Headquarters(headquarters, city, if (hasWork) work else fallback.some),
        others,
        closed,
      )
    }

  /** Some of `values`, in the same order. */
  def genSubset[A](values: List[A]): Gen[List[A]] =
    traverse(values)(value => Gen.boolean.map(Option.when(_)(value))).map(_.flatten)

  def genCountry(code: Country.Code): Gen[Country] =
    for {
      name      <- genWords(2)
      continent <- genContinent
      latitude  <- Gen.double(Range.linearFrac(-60.0, 75.0))
      longitude <- Gen.double(Range.linearFrac(-170.0, 180.0))
    } yield Country(
      code,
      Country.Name.unsafeFrom(NonBlankString.unsafeFrom(name)),
      continent,
      GeoPoint(GeoPoint.Latitude.unsafeFrom(latitude), GeoPoint.Longitude.unsafeFrom(longitude)),
    )

  /** Countries with different codes, and 1 to 4 companies with different names and their headquarters in each
    * country. Each company has offices in some of the other countries. The parts never have `aq` (Antarctica), so
    * that a test can use it as a country that is not in the list.
    */
  val genParts: Gen[(List[Country], List[Company])] =
    for {
      codes     <- genCountryCode.filter(_.value =!= "aq").list(Range.linear(1, 6)).map(_.distinct)
      countries <- traverse(codes)(genCountry)
      companies <- traverse(codes) { code =>
                     Gen.int(Range.linear(1, 4)).flatMap { count =>
                       traverse((1 to count).toList) { index =>
                         for {
                           name    <- genWords(2)
                           offices <- genSubset(codes.filterNot(_ === code))
                           company <- genCompany(s"$name ${code.value} ${index.toString}", code, offices)
                         } yield company
                       }
                     }
                   }
    } yield (countries, companies.flatten)

  val genCatalog: Gen[Catalog] =
    genParts.map {
      case (countries, companies) =>
        Catalog.from(countries, companies).fold(errors => sys.error(errors.toList.mkString(", ")), identity)
    }

  def traverse[A, B](values: List[A])(f: A => Gen[B]): Gen[List[B]] =
    values.foldRight(Gen.constant(List.empty[B])) { (value, acc) =>
      for {
        head <- f(value)
        tail <- acc
      } yield head :: tail
    }
}
