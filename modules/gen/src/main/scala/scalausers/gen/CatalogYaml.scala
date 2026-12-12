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
  def decode(yaml: String): Either[String, Catalog] =
    io.circe
      .yaml
      .v12
      .parser
      .parse(yaml)
      .leftMap(failure => s"The data file is not valid YAML: ${failure.getMessage}")
      .flatMap(_.as[Catalog].leftMap(failure => s"The data file is not valid: ${failure.show}"))

  def readResource: Either[String, String] =
    Option(getClass.getResourceAsStream(ResourcePath))
      .toRight(s"The data file $ResourcePath is not on the class path.")
      .flatMap { stream =>
        Using(Source.fromInputStream(stream, StandardCharsets.UTF_8.name))(_.mkString)
          .toEither
          .leftMap(error => s"Cannot read $ResourcePath: ${error.getMessage}")
      }

  def fromResource: Either[String, Catalog] = readResource.flatMap(decode)
}
