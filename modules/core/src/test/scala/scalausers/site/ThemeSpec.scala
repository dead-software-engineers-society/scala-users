package scalausers.site

import hedgehog.*
import hedgehog.runner.*
import scalausers.model.Country

object ThemeSpec extends Properties {

  override def tests: List[Test] = List(
    example("the 3 themes, with the system theme first, have the values system, light and dark", slugs),
    property("fromSlug(slug(theme)) gives the theme back", roundTrip),
    example("a first visit, with no stored choice, uses the theme of the system", default),
    example("the description has the numbers of companies and countries", description),
    example("the flag of a country is a file in the flags folder", flagPath),
    example("the link to ask for a new company opens a new issue with the form", addCompanyUrl),
    example("the addresses in the repository start with the address of the repository", repositoryUrls),
  )

  private val genTheme: Gen[Theme] = Gen.elementUnsafe(Theme.all)

  def slugs: Result =
    Result.all(
      List(
        Theme.all ==== List(Theme.System, Theme.Light, Theme.Dark),
        Theme.all.map(Theme.slug) ==== List("system", "light", "dark"),
        Theme.fromSlug("blue") ==== None,
        Theme.fromSlug("") ==== None,
      )
    )

  def roundTrip: Property =
    for {
      theme <- genTheme.log("theme")
    } yield Theme.fromSlug(Theme.slug(theme)) ==== Some(theme)

  def default: Result = Theme.default ==== Theme.System

  def description: Result =
    Site.description(147, 31) ==== "147 companies in 31 countries that are known to use Scala. " +
      "Each one links to a public source: a repository, an engineering blog, a talk or a job ad."

  def addCompanyUrl: Result =
    Result.all(
      List(
        Site.IssueFormFile ==== "add-company.yml",
        Site
          .AddCompanyUrl
          .value ==== "https://github.com/dead-software-engineers-society/scala-users/issues/new?template=add-company.yml",
      )
    )

  def repositoryUrls: Result =
    Result.all(
      List(
        Site.RepositoryUrl.value ==== "https://github.com/dead-software-engineers-society/scala-users",
        Site
          .DataFileUrl
          .value ==== s"${Site.RepositoryUrl.value}/blob/main/modules/core/src/main/resources/data/companies.yaml",
        Site.AddCompanyUrl.value ==== s"${Site.RepositoryUrl.value}/issues/new?template=${Site.IssueFormFile}",
        Site.OfficeFormFile ==== "add-office.yml",
        Site.AddOfficeUrl.value ==== s"${Site.RepositoryUrl.value}/issues/new?template=${Site.OfficeFormFile}",
      )
    )

  def flagPath: Result = Site.flagPath(Country.Code("au")) ==== "flags/au.svg"
}
