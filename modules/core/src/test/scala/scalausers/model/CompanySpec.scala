package scalausers.model

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.all.*
import scalausers.Gens

object CompanySpec extends Properties {

  override def tests: List[Test] = List(
    property("locations has the headquarters first, then the offices in their order", locationsOrder),
    property("the country, the city and the work of a location are its fields", locationFields),
    example("work is the work of the headquarters, or else of the first office that has one", companyWork),
    example("the work of a card is the work of its location, or else the first work of the company", entryWork),
    example("the status of a card is closed for a closed company, else the status of its work", entryStatus),
  )

  private val au = Country.Code("au")
  private val nz = Country.Code("nz")
  private val jp = Country.Code("jp")

  private def work(use: String): ScalaWork =
    ScalaWork(
      Company.ScalaUse.unsafeFrom(NonBlankString.unsafeFrom(use)),
      Evidence(
        HttpsUrl.unsafeFrom(Uri("https://example.com/a")),
        EvidenceType.Talk,
        EvidenceDate.OfYear(EvidenceDate.Year(2024)),
      ),
      Status.Active,
      none[Company.City],
    )

  private def company(headquarters: Option[ScalaWork], offices: List[Location.Office]): Company =
    Company(
      Company.Name(NonBlankString("Scala Shop")),
      Company.Slug("scala-shop"),
      Location.Headquarters(au, Company.City(NonBlankString("Sydney")), headquarters),
      offices,
      none[EvidenceDate],
    )

  private def office(code: Country.Code, work: Option[ScalaWork]): Location.Office =
    Location.Office(code, none[Company.City], work)

  def locationsOrder: Property =
    for {
      offices <- Gens.genSubset(List(nz, jp, Country.Code("de"), Country.Code("fr"))).log("offices")
      company <- Gens.genCompany("Scala Shop", au, offices).log("company")
    } yield company.locations ==== (company.headquarters :: company.offices)

  def locationFields: Property =
    for {
      company <- Gens.genCompany("Scala Shop", au, List(nz, jp)).log("company")
    } yield Result.all(
      List(
        company.locations.map(_.country) ==== List(au, nz, jp),
        company.locations.map(_.city) ==== (company.headquarters.city.some :: company.offices.map(_.city)),
        company.locations.map(_.work) ==== (company.headquarters.work :: company.offices.map(_.work)),
        company.locations.map(_.isHeadquarters) ==== List(true, false, false),
      )
    )

  def companyWork: Result =
    Result.all(
      List(
        company(work("A").some, List(office(nz, work("B").some))).work ==== (au -> work("A")).some,
        company(none[ScalaWork], List(office(nz, none[ScalaWork]), office(jp, work("C").some))).work ==== (
          jp                                                                    -> work("C")
        ).some,
        company(none[ScalaWork], List(office(nz, none[ScalaWork]))).work ==== none[(Country.Code, ScalaWork)],
      )
    )

  def entryWork: Result = {
    val shop = company(work("A").some, List(office(nz, work("B").some), office(jp, none[ScalaWork])))
    Result.all(
      List(
        CompanyLocation(shop, shop.headquarters).work ==== (au           -> work("A")).some,
        CompanyLocation(shop, office(nz, work("B").some)).work ==== (nz  -> work("B")).some,
        CompanyLocation(shop, office(jp, none[ScalaWork])).work ==== (au -> work("A")).some,
      )
    )
  }

  def entryStatus: Result = {
    val shop   = company(work("A").some, List(office(nz, none[ScalaWork])))
    val closed = shop.copy(closed = EvidenceDate.OfYear(EvidenceDate.Year(2023)).some)
    Result.all(
      List(
        CompanyLocation(shop, shop.headquarters).status ==== Status.Active.some,
        CompanyLocation(closed, closed.headquarters).status ==== Status.Closed.some,
        CompanyLocation(closed, office(nz, none[ScalaWork])).status ==== Status.Closed.some,
      )
    )
  }
}
