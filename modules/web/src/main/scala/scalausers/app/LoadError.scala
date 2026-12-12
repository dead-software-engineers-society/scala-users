package scalausers.app

import cats.Eq
import cats.derived.*
import scalausers.site.Site

/** A reason why the web app cannot load the data. [[LoadError.message]] is the text on the page. */
enum LoadError derives Eq {

  /** The server answered with a status that is not a success, for example 404. */
  case HttpStatus(status: Int)

  /** The response is not valid data. */
  case InvalidData(reason: String)

  /** The request did not get a response, for example because the network is down. */
  case RequestFailed(reason: String)
}

object LoadError {

  def message(error: LoadError): String = error match {
    case LoadError.HttpStatus(status) => s"HTTP ${status.toString} for ${Site.DataPath}"
    case LoadError.InvalidData(reason) => reason
    case LoadError.RequestFailed(reason) => reason
  }
}
