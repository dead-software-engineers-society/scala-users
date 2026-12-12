package scalausers.site

/** Facts about the site that the generator and the web app share. */
object Site {

  val Title: String = "Scala Users"

  val Url: String = "https://scala-users.dses.io/"

  val RepositoryUrl: String = "https://github.com/kevin-lee/scala-users"

  /** The data file in the repository, for the link that asks visitors to add a company. */
  val DataFileUrl: String = s"$RepositoryUrl/blob/main/modules/core/src/main/resources/data/companies.yaml"

  def description(companies: Int, countries: Int): String =
    s"${companies.toString} companies in ${countries.toString} countries that are known to use Scala. " +
      "Each one links to a public source: a repository, an engineering blog, a talk or a job ad."

  /** The key of the theme choice in `localStorage`, and the attribute on `<html>` that the styles read. */
  val ThemeStorageKey: String = "scala-users.theme"
  val ThemeAttribute: String  = "data-theme"

  /** The address of the data that the web app loads, relative to the page. `gen` writes the file. */
  val DataPath: String = "data/companies.json"

  /** The address of the flag of a country, relative to the page. `gen` copies the files. */
  def flagPath(code: String): String = s"flags/$code.svg"
}
