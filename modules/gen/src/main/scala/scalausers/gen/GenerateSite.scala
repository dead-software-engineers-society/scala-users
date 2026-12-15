package scalausers.gen

import cats.syntax.all.*
import extras.render.syntax.*
import io.circe.syntax.*
import scalausers.model.Catalog
import scalausers.site.Site

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

/** The files that [[GenerateSite]] reads and writes, in the root folder of the repository. */
final case class SitePaths(indexHtml: Path, mainJs: Path, dataJson: Path, flagSource: Path, flagTarget: Path)

object SitePaths {

  /** `index.html` and `main.js` are the entry files of Vite. `static/public` is the public folder of Vite,
    * so its files are in the site with the same paths.
    */
  def under(root: Path): SitePaths = {
    val public = root.resolve("static").resolve("public")
    SitePaths(
      indexHtml = root.resolve("index.html"),
      mainJs = root.resolve("main.js"),
      dataJson = Site.DataPath.split('/').foldLeft(public)(_.resolve(_)),
      flagSource = root.resolve("node_modules").resolve("flag-icons").resolve("flags").resolve("4x3"),
      flagTarget = public.resolve("flags"),
    )
  }
}

/** Reads and validates the data file, and writes the generated files of the site:
  *
  *   - `index.html`: the page, with the list of all companies for a browser with no JavaScript
  *   - `main.js`: the entry of the web app for Vite
  *   - `static/public/data/companies.json`: the data that the web app loads
  *   - `static/public/flags/`: the flag of each country of the data
  *
  * Run it with `sbt gen/run`. The npm scripts `predev` and `prebuild` run it. It needs `npm install` first,
  * because the flags come from the npm package `flag-icons`.
  */
object GenerateSite {

  /** The entry of the web app. The Vite plugin for Scala.js gives the address `scalajs:main.js`. */
  val MainJsContent: String = "import \"scalajs:main.js\";\n"

  private def write(path: Path, content: String): Either[GenError, Unit] =
    Either
      .catchNonFatal {
        Option(path.getParent).foreach(Files.createDirectories(_))
        val _ = Files.write(path, content.getBytes(StandardCharsets.UTF_8))
      }
      .leftMap(error => GenError.WriteFailed(path, error.toString))

  /** Writes all files, or nothing when the data is not valid or a flag is missing. `index.html` has the Google tag
    * when `analytics` has IDs.
    */
  def generate(yaml: String, paths: SitePaths, analytics: Option[Analytics]): Either[GenError, Catalog] =
    for {
      catalog <- CatalogYaml.decode(yaml)
      _       <- Flags.copy(catalog.countries.map(_.code), paths.flagSource, paths.flagTarget)
      _       <- write(paths.dataJson, catalog.asJson.noSpaces)
      _       <- write(paths.indexHtml, IndexHtml.render(catalog, analytics))
      _       <- write(paths.mainJs, MainJsContent)
    } yield catalog

  def main(args: Array[String]): Unit =
    (for {
      analytics <- Analytics.fromSetting(sys.env.get(Analytics.SettingName))
      yaml      <- CatalogYaml.readResource
      catalog   <- generate(yaml, SitePaths.under(Paths.get("")), analytics)
    } yield (catalog, analytics)) match {
      case Left(error) =>
        Console.err.println(GenError.message(error))
        sys.exit(1)
      case Right((catalog, analytics)) =>
        println(
          s"Generated index.html, main.js, ${Site.DataPath} and the flags of ${catalog.countries.length.toString} countries " +
            s"from ${catalog.companies.length.toString} companies."
        )
        println(
          analytics.fold(s"index.html has no Google Analytics, because ${Analytics.SettingName} is not set.")(found =>
            s"index.html has Google Analytics for ${found.ids.toList.map(_.render).mkString(", ")}."
          )
        )
    }
}
