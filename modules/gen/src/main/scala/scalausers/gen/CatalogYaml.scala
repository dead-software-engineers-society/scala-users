package scalausers.gen

import cats.syntax.all.*
import scalausers.data.CatalogCodecs.given
import scalausers.model.Catalog

import java.nio.charset.StandardCharsets
import scala.io.Source
import scala.util.Using

/** Reads the data file of the site. */
object CatalogYaml {

  /** The data file on the class path. In the repository it is `modules/core/src/main/resources/data/companies.yaml`. */
  val ResourcePath: String = "/data/companies.yaml"

  /** Parses the YAML and checks all rules of the data. The error says which rule the data does not follow. */
  def decode(yaml: String): Either[GenError, Catalog] =
    io.circe
      .yaml
      .v12
      .parser
      .parse(yaml)
      .leftMap(failure => GenError.InvalidYaml(failure.getMessage))
      .flatMap(_.as[Catalog].leftMap(failure => GenError.InvalidData(failure.show)))

  def readResource: Either[GenError, String] =
    Option(getClass.getResourceAsStream(ResourcePath))
      .toRight(GenError.MissingResource(ResourcePath))
      .flatMap { stream =>
        Using(Source.fromInputStream(stream, StandardCharsets.UTF_8.name))(_.mkString)
          .toEither
          .leftMap(error => GenError.UnreadableResource(ResourcePath, error.getMessage))
      }

  def fromResource: Either[GenError, Catalog] = readResource.flatMap(decode)
}
