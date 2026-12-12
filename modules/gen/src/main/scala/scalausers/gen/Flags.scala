package scalausers.gen

import cats.syntax.all.*
import scalausers.model.CountryCode

import java.nio.file.{Files, Path, StandardCopyOption}
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** The flags of the countries. The SVG files come from the npm package `flag-icons`. */
object Flags {

  private def fileName(code: CountryCode): String = s"${code.value}.svg"

  /** Copies the flag of each country from `source` to `target`, and removes the other `.svg` files of `target`,
    * so that the site has the flags of the countries of the data and no others. It copies nothing when a
    * flag is missing. The result is the number of flags.
    */
  def copy(codes: List[CountryCode], source: Path, target: Path): Either[String, Int] = {
    val wanted  = codes.distinct
    val missing = wanted.filterNot(code => Files.isRegularFile(source.resolve(fileName(code))))
    if (missing.nonEmpty) {
      (s"No flag file in ${source.toString} for: ${missing.map(_.value).mkString(", ")}. " +
        "Run `npm install` first, which installs the package `flag-icons`. " +
        "If the package has no flag for a country code, the code is not valid.").asLeft[Int]
    } else {
      Either
        .catchNonFatal {
          val _     = Files.createDirectories(target)
          val names = wanted.map(fileName).toSet
          val stale = Using.resource(Files.list(target)) { files =>
            files.iterator.asScala.toList.filter { file =>
              val name = file.getFileName.toString
              name.endsWith(".svg") && !names.contains(name)
            }
          }
          stale.foreach(Files.delete)
          wanted.foreach { code =>
            val name = fileName(code)
            val _    = Files.copy(source.resolve(name), target.resolve(name), StandardCopyOption.REPLACE_EXISTING)
          }
          wanted.length
        }
        .leftMap(error => s"Cannot copy the flags to ${target.toString}: ${error.toString}")
    }
  }
}
