package scalausers.gen

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import io.circe.parser.decode
import io.circe.syntax.*
import scalausers.Gens
import scalausers.data.CatalogCodecs.given
import scalausers.model.{Catalog, CountryCode}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

object GenerateSiteSpec extends Properties {

  override def tests: List[Test] = List(
    example("main.js imports the Scala.js app", mainJs),
    example("the paths of the generated files are the entry files of Vite and its public folder", paths),
    property("generate writes index.html, main.js, the data for the web app and the flags", writesFiles).withTests(20),
    property("generate writes nothing when the data is not valid", invalidData).withTests(10),
    property("generate fails, and names the countries, when a flag file is missing", missingFlag).withTests(10),
    example("the flags of countries that are no longer in the data are removed", staleFlags),
    example("Flags.copy copies only the flags of the countries", copyFlags),
  )

  private def read(path: Path): String = new String(Files.readAllBytes(path), StandardCharsets.UTF_8)

  private def write(path: Path, content: String): Unit = {
    val _ = Files.createDirectories(path.getParent)
    val _ = Files.write(path, content.getBytes(StandardCharsets.UTF_8))
  }

  /** A site folder with a flag source that has the flags of the given countries. */
  private def siteWith(flags: List[CountryCode]): (Path, SitePaths) = {
    val root  = Files.createTempDirectory("scala-users-gen")
    val paths = SitePaths.under(root)
    val _     = Files.createDirectories(paths.flagSource)
    flags.foreach(code => write(paths.flagSource.resolve(s"${code.value}.svg"), s"<svg>${code.value}</svg>"))
    (root, paths)
  }

  def paths: Result = {
    val root  = java.nio.file.Paths.get("site")
    val paths = SitePaths.under(root)
    Result.all(
      List(
        paths.indexHtml.toString ==== "site/index.html",
        paths.mainJs.toString ==== "site/main.js",
        paths.dataJson.toString ==== "site/static/public/data/companies.json",
        paths.flagSource.toString ==== "site/node_modules/flag-icons/flags/4x3",
        paths.flagTarget.toString ==== "site/static/public/flags",
      )
    )
  }

  def mainJs: Result = GenerateSite.MainJsContent ==== "import \"scalajs:main.js\";\n"

  def writesFiles: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val codes      = catalog.countries.map(_.code)
      val (_, paths) = siteWith(CountryCode.unsafeFrom("zz") :: codes)
      val result     = GenerateSite.generate(catalog.asJson.spaces2, paths)
      Result.all(
        List(
          result ==== Right(catalog),
          read(paths.indexHtml) ==== IndexHtml.render(catalog),
          read(paths.mainJs) ==== GenerateSite.MainJsContent,
          decode[Catalog](read(paths.dataJson)).leftMap(_.getMessage) ==== Right(catalog),
          Result.all(
            codes.map(code => read(paths.flagTarget.resolve(s"${code.value}.svg")) ==== s"<svg>${code.value}</svg>")
          ),
          Result
            .assert(codes.exists(_.value === "zz") || !Files.exists(paths.flagTarget.resolve("zz.svg")))
            .log("a flag of a country that is not in the data was copied"),
        )
      )
    }

  def invalidData: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val (_, paths) = siteWith(catalog.countries.map(_.code))
      val broken     = catalog.asJson.spaces2.replace("\"https://", "\"http://")
      val result     = GenerateSite.generate(broken, paths)
      Result.all(
        List(
          Result.assert(result.isLeft).log("http URLs must not be valid"),
          Result.assert(!Files.exists(paths.indexHtml)).log("index.html was written"),
          Result.assert(!Files.exists(paths.dataJson)).log("the data file was written"),
          Result.assert(!Files.exists(paths.flagTarget)).log("flags were copied"),
        )
      )
    }

  def missingFlag: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val codes      = catalog.countries.map(_.code)
      val (_, paths) = siteWith(codes.drop(1))
      GenerateSite.generate(catalog.asJson.spaces2, paths) match {
        case Left(error) =>
          val message = GenError.message(error)
          Result.all(
            List(
              Result.assert(codes.headOption.forall(code => message.contains(code.value))).log(message),
              Result.assert(message.contains("npm install")).log(message),
            )
          )
        case Right(_) => Result.failure.log("The missing flag was not found")
      }
    }

  def staleFlags: Result = {
    val au         = CountryCode.unsafeFrom("au")
    val (_, paths) = siteWith(List(au))
    write(paths.flagTarget.resolve("xx.svg"), "<svg>old</svg>")
    write(paths.flagTarget.resolve("notes.txt"), "not a flag")
    val result     = Flags.copy(List(au), paths.flagSource, paths.flagTarget)
    Result.all(
      List(
        result ==== Right(1),
        Result.assert(Files.exists(paths.flagTarget.resolve("au.svg"))).log("au.svg"),
        Result.assert(!Files.exists(paths.flagTarget.resolve("xx.svg"))).log("xx.svg stays"),
        Result.assert(Files.exists(paths.flagTarget.resolve("notes.txt"))).log("a file that is not a flag was removed"),
      )
    )
  }

  def copyFlags: Result = {
    val codes      = List("au", "jp", "no").map(CountryCode.unsafeFrom)
    val (_, paths) = siteWith(
      codes ++ List("us", "fr").map(CountryCode.unsafeFrom)
    )
    val result     = Flags.copy(codes, paths.flagSource, paths.flagTarget)
    val copied = Files.list(paths.flagTarget).toArray.toList.map(_.toString.split('/').lastOption.getOrElse("")).sorted
    Result.all(
      List(
        result ==== Right(3),
        copied ==== List("au.svg", "jp.svg", "no.svg"),
        Flags
          .copy(List(CountryCode.unsafeFrom("qq")), paths.flagSource, paths.flagTarget)
          .isLeft ==== true,
      )
    )
  }
}
