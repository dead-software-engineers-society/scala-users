package scalausers.service

import cats.effect.IO
import cats.syntax.all.*
import io.circe.parser.decode
import org.scalajs.dom
import scalausers.data.CatalogCodecs.given
import scalausers.model.Catalog
import scalausers.site.Site

/** Loads the data that `gen` wrote from the data file. */
object CatalogRepository {

  /** The address is relative to the page, so it works at the root of a domain and in a folder. */
  def load: IO[Either[String, Catalog]] =
    IO.fromPromise(IO(dom.fetch(Site.DataPath)))
      .flatMap { response =>
        if (response.ok) {
          IO.fromPromise(IO(response.text())).map(raw => decode[Catalog](raw).leftMap(_.getMessage))
        } else {
          IO.pure(s"HTTP ${response.status.toString} for ${Site.DataPath}".asLeft[Catalog])
        }
      }
      .handleError(error => Option(error.getMessage).getOrElse("The data did not load").asLeft[Catalog])
}
