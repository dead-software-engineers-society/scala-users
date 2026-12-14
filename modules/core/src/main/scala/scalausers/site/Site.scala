package scalausers.site

import extras.render.syntax.*
import refined4s.types.all.*
import scalausers.model.Country

/** Facts about the site that the generator and the web app share. */
object Site {

  val Title: String = "Scala Users"

  /* The addresses are literals, so `Uri` checks them at compile time. `ThemeSpec` checks that the addresses in the
   * repository start with `RepositoryUrl`, and that `AddCompanyUrl` has `IssueFormFile`.
   */

  val Url: Uri = Uri("https://scala-users.dses.io/")

  val RepositoryUrl: Uri = Uri("https://github.com/dead-software-engineers-society/scala-users")

  /** The data file in the repository, for the link on the page that shows when the data did not load. */
  val DataFileUrl: Uri =
    Uri(
      "https://github.com/dead-software-engineers-society/scala-users/blob/main/modules/core/src/main/resources/data/companies.yaml"
    )

  /** The file in `.github/ISSUE_TEMPLATE` that has the form with which a visitor asks for a new company. */
  val IssueFormFile: String = "add-company.yml"

  /** A new issue in the repository that starts with the form. */
  val AddCompanyUrl: Uri =
    Uri("https://github.com/dead-software-engineers-society/scala-users/issues/new?template=add-company.yml")

  /** The file in `.github/ISSUE_TEMPLATE` that has the form with which a visitor asks for a new office of a company
    * that the site lists already.
    */
  val OfficeFormFile: String = "add-office.yml"

  /** A new issue in the repository that starts with the form for an office. */
  val AddOfficeUrl: Uri =
    Uri("https://github.com/dead-software-engineers-society/scala-users/issues/new?template=add-office.yml")

  def description(companies: Int, countries: Int): String =
    s"${companies.toString} companies in ${countries.toString} countries that are known to use Scala. " +
      "Each one links to a public source: a repository, an engineering blog, a talk or a job ad."

  /** The key of the theme choice in `localStorage`, and the attribute on `<html>` that the styles read. */
  val ThemeStorageKey: String = "scala-users.theme"
  val ThemeAttribute: String  = "data-theme"

  /** The address of the data that the web app loads, relative to the page. `gen` writes the file. */
  val DataPath: String = "data/companies.json"

  /** The address of the flag of a country, relative to the page. `gen` copies the files. */
  def flagPath(code: Country.Code): String = s"flags/${code.render}.svg"
}
