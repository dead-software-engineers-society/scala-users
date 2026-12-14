package scalausers.model

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import scalausers.Gens

/** The `Eq` instances that Kittens derives give the same answer as `==`. */
object DerivedEqSpec extends Properties {

  override def tests: List[Test] = List(
    property("Eq[Catalog] is reflexive", catalogReflexive),
    property("Eq[Catalog] agrees with == for 2 catalogs", catalogAgrees),
    property("Eq[Company] agrees with == for 2 companies", companyAgrees),
    property("Eq[EvidenceDate] agrees with == for 2 dates", evidenceDateAgrees),
    property("Eq[CatalogError] agrees with == for 2 errors", catalogErrorAgrees),
  )

  private def agrees[A: cats.Eq](a: A, b: A): Result =
    (a === b) ==== (a == b)

  def catalogReflexive: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield Result.assert(catalog === catalog)

  def catalogAgrees: Property =
    for {
      a <- Gens.genCatalog.log("a")
      b <- Gens.genCatalog.log("b")
    } yield agrees(a, b)

  def companyAgrees: Property =
    for {
      code <- Gens.genCountryCode.log("code")
      a    <- Gens.genCompany("Alpha", code, List(Country.Code("aq"))).log("a")
      b    <- Gen.choice1(Gen.constant(a), Gens.genCompany("Alpha", code, List(Country.Code("aq")))).log("b")
    } yield agrees(a, b)

  def evidenceDateAgrees: Property =
    for {
      a <- Gens.genEvidenceDate.log("a")
      b <- Gens.genEvidenceDate.log("b")
    } yield agrees(a, b)

  def catalogErrorAgrees: Property =
    for {
      code  <- Gens.genCountryCode.log("code")
      other <- Gens.genCountryCode.log("other")
      errors = List[CatalogError](CatalogError.DuplicateCountry(code), CatalogError.UnusedCountry(other))
      a <- Gen.elementUnsafe(errors).log("a")
      b <- Gen.elementUnsafe(errors).log("b")
    } yield agrees(a, b)
}
