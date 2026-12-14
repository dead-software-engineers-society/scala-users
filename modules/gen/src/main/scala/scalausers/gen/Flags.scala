package scalausers.gen

import cats.syntax.all.*
import extras.render.syntax.*
import scalausers.model.Country

import java.nio.file.{Files, Path, StandardCopyOption}
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** The flags of the countries. The SVG files come from the npm package `flag-icons`. */
object Flags {

  private def fileName(code: Country.Code): String = s"${code.render}.svg"

  /** Copies the flag of each country from `source` to `target`, and removes the other `.svg` files of `target`,
    * so that the site has the flags of the countries of the data and no others. It copies nothing when a
    * flag is missing. The result is the number of flags.
    */
  def copy(codes: List[Country.Code], source: Path, target: Path): Either[GenError, Int] = {
    val wanted  = codes.distinct
    val missing = wanted.filterNot(code => Files.isRegularFile(source.resolve(fileName(code))))
    if (missing.nonEmpty) {
      GenError.MissingFlags(source, missing).asLeft[Int]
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
        .leftMap(error => GenError.FlagCopyFailed(target, error.toString))
    }
  }
}
