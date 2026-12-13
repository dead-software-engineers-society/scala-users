package scalausers.site

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import scalausers.model.CountryCode

object ThemeSpec extends Properties {

  override def tests: List[Test] = List(
    example("the 2 themes have the values light and dark", slugs),
    property("fromSlug(slug(theme)) gives the theme back", roundTrip),
    property("other gives the other theme, and two times gives the same theme", other),
    example("the description has the numbers of companies and countries", description),
    example("the flag of a country is a file in the flags folder", flagPath),
    example("the link to ask for a new company opens a new issue with the form", addCompanyUrl),
  )

  private val genTheme: Gen[Theme] = Gen.elementUnsafe(Theme.all)

  def slugs: Result =
    Result.all(
      List(
        Theme.all.map(Theme.slug) ==== List("light", "dark"),
        Theme.fromSlug("blue") ==== None,
        Theme.fromSlug("") ==== None,
      )
    )

  def roundTrip: Property =
    for {
      theme <- genTheme.log("theme")
    } yield Theme.fromSlug(Theme.slug(theme)) ==== Some(theme)

  def other: Property =
    for {
      theme <- genTheme.log("theme")
    } yield Result.all(
      List(
        Result.assert(Theme.other(theme) =!= theme),
        Theme.other(Theme.other(theme)) ==== theme,
      )
    )

  def description: Result =
    Site.description(147, 31) ==== "147 companies in 31 countries that are known to use Scala. " +
      "Each one links to a public source: a repository, an engineering blog, a talk or a job ad."

  def addCompanyUrl: Result =
    Result.all(
      List(
        Site.IssueFormFile ==== "add-company.yml",
        Site.AddCompanyUrl ==== "https://github.com/dead-software-engineers-society/scala-users/issues/new?template=add-company.yml",
      )
    )

  def flagPath: Result = Site.flagPath(CountryCode.unsafeFrom("au")) ==== "flags/au.svg"
}
