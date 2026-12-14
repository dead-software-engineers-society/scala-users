package scalausers.model

import hedgehog.*
import hedgehog.runner.*
import scalausers.Gens

object EnumsSpec extends Properties {

  override def tests: List[Test] = List(
    property("Status: fromSlug(slug(status)) gives the status back", statusRoundTrip),
    example("Status has exactly the 3 values: active, old evidence and closed", statusValues),
    example("Status: an unknown value does not parse", statusInvalid),
    property("Status.ofDate is active from 2022 and old evidence before 2022", statusOfDate),
    property("EvidenceType: fromSlug(slug(kind)) gives the kind back", evidenceTypeRoundTrip),
    example("EvidenceType has the 7 accepted kinds of evidence", evidenceTypeValues),
    property("Continent: fromSlug(slug(continent)) gives the continent back", continentRoundTrip),
    example("Continent has 6 values with a name each", continentValues),
    example("slugs are lower case with hyphens", slugShape),
  )

  def statusRoundTrip: Property =
    for {
      status <- Gens.genStatus.log("status")
    } yield Status.fromSlug(Status.slug(status)) ==== Some(status)

  def statusValues: Result =
    Result.all(
      List(
        Status.all.map(Status.slug) ==== List("active", "old-evidence", "closed"),
        Status.all.map(Status.label) ==== List("Active", "Old evidence", "Closed"),
      )
    )

  def statusInvalid: Result =
    Result.all(
      List("moved-away", "unverified", "Active", "old evidence", "").map(raw => Status.fromSlug(raw) ==== None)
    )

  def statusOfDate: Property =
    for {
      date <- Gens.genEvidenceDate.log("date")
    } yield Status.ofDate(date) ==== (if (EvidenceDate.year(date).value >= 2022) Status.Active else Status.OldEvidence)

  def evidenceTypeRoundTrip: Property =
    for {
      kind <- Gens.genEvidenceType.log("kind")
    } yield EvidenceType.fromSlug(EvidenceType.slug(kind)) ==== Some(kind)

  def evidenceTypeValues: Result =
    Result.all(
      List(
        EvidenceType.all.map(EvidenceType.slug) ==== List(
          "engineering-blog",
          "open-source",
          "job-ad",
          "careers-page",
          "talk",
          "case-study",
          "adopter-list",
        ),
        EvidenceType.all.map(EvidenceType.label) ==== List(
          "Engineering blog",
          "Open source",
          "Job ad",
          "Careers page",
          "Talk",
          "Case study",
          "Adopter list",
        ),
        EvidenceType.fromSlug("news") ==== None,
        EvidenceType.fromSlug("other") ==== None,
      )
    )

  def continentRoundTrip: Property =
    for {
      continent <- Gens.genContinent.log("continent")
    } yield Continent.fromSlug(Continent.slug(continent)) ==== Some(continent)

  def continentValues: Result =
    Result.all(
      List(
        Continent.all.map(Continent.slug) ==== List(
          "europe",
          "asia",
          "north-america",
          "south-america",
          "oceania",
          "africa",
        ),
        Continent.all.map(Continent.name) ==== List(
          "Europe",
          "Asia",
          "North America",
          "South America",
          "Oceania",
          "Africa",
        ),
        Continent.fromSlug("antarctica") ==== None,
      )
    )

  def slugShape: Result = {
    val slugs =
      Status.all.map(Status.slug) ++ EvidenceType.all.map(EvidenceType.slug) ++ Continent.all.map(Continent.slug)
    Result.all(slugs.map(slug => Result.assert(slug.matches("[a-z]+(-[a-z]+)*")).log(slug)))
  }
}
