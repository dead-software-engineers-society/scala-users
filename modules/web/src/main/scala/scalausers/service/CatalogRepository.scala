package scalausers.service

import cats.effect.IO
import cats.syntax.all.*
import io.circe.parser.decode
import org.scalajs.dom
import scalausers.app.LoadError
import scalausers.data.CatalogCodecs.given
import scalausers.model.Catalog
import scalausers.site.Site

/** Loads the data that `gen` wrote from the data file. */
object CatalogRepository {

  /** The address is relative to the page, so it works at the root of a domain and in a folder. */
  def load: IO[Either[LoadError, Catalog]] =
    IO.fromPromise(IO(dom.fetch(Site.DataPath)))
      .flatMap { response =>
        if (response.ok) {
          IO.fromPromise(IO(response.text()))
            .map(raw => decode[Catalog](raw).leftMap(error => LoadError.InvalidData(error.getMessage)))
        } else {
          IO.pure(LoadError.HttpStatus(response.status).asLeft[Catalog])
        }
      }
      .handleError(error =>
        LoadError.RequestFailed(Option(error.getMessage).getOrElse("The data did not load")).asLeft[Catalog]
      )
}
