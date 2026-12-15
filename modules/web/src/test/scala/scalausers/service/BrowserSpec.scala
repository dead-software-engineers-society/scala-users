package scalausers.service

import hedgehog.*
import hedgehog.runner.*

import scala.scalajs.js

/** Tests of [[Browser.sendPageView]] in Node.js. Node.js has no `window` and no `gtag`, so each test sets stubs on
  * `globalThis` and removes them at the end.
  */
object BrowserSpec extends Properties {

  override def tests: List[Test] = List(
    example("with no gtag, sendPageView does nothing and does not fail", noGtag),
    example("sendPageView sends a page_view with the full address, hash included, and the title", pageView),
  )

  private val global: js.Dynamic = js.Dynamic.global.globalThis

  private def withStubs[A](gtag: Option[js.Function], href: String)(run: => A): A = {
    global.updateDynamic("window")(js.Dynamic.literal(location = js.Dynamic.literal(href = href)))
    gtag.foreach(function => global.updateDynamic("gtag")(function))
    try run
    finally {
      val _ = js.special.delete(global, "window")
      val _ = js.special.delete(global, "gtag")
    }
  }

  def noGtag: Result =
    withStubs(None, "https://scala-users.dses.io/#/countries") {
      Browser.sendPageView("Countries - Scala Users")
      Result.assert(js.typeOf(global.gtag) == "undefined").log("gtag must stay undefined")
    }

  def pageView: Result = {
    val calls                                                = js.Array[(String, String, js.Dynamic)]()
    val gtag: js.Function3[String, String, js.Dynamic, Unit] = (command, event, params) => {
      val _ = calls.push((command, event, params))
    }
    val href                                                 = "https://scala-users.dses.io/#/company/zalando"
    withStubs(Some(gtag), href) {
      Browser.sendPageView("Zalando - Scala Users")
    }
    calls.toList match {
      case List((command, event, params)) =>
        Result.all(
          List(
            command ==== "event",
            event ==== "page_view",
            params.page_location.toString ==== href,
            params.page_title.toString ==== "Zalando - Scala Users",
          )
        )
      case other =>
        Result.failure.log(s"gtag must be called one time, but was called ${other.length.toString} times")
    }
  }
}
