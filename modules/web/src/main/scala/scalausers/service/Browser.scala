package scalausers.service

import cats.effect.IO
import cats.syntax.all.*
import org.scalajs.dom
import scalausers.site.{Site, Theme}
import scalausers.view.Ids

import scala.scalajs.js

/** The side effects of the app in the browser. */
object Browser {

  /** The theme that the script of `index.html` set on `<html>` before the app started. */
  def currentTheme: IO[Theme] =
    IO(
      Option(dom.document.documentElement.getAttribute(Site.ThemeAttribute))
        .flatMap(Theme.fromSlug)
        .getOrElse(Theme.default)
    )

  def showTheme(theme: Theme): IO[Unit] =
    IO(dom.document.documentElement.setAttribute(Site.ThemeAttribute, Theme.slug(theme)))

  /** A browser can refuse `localStorage`, for example in a private window. Then the choice lasts until the page closes. */
  def storeTheme(theme: Theme): IO[Unit] =
    IO(dom.window.localStorage.setItem(Site.ThemeStorageKey, Theme.slug(theme))).handleError(_ => ())

  def setTitle(title: String): IO[Unit] = IO { dom.document.title = title }

  def open(href: String): IO[Unit] = IO { dom.window.location.href = href }

  /** Sends a page view to Google Analytics, with the full address, hash included, because the routes are in the hash.
    * `index.html` defines `gtag` only when the site is built with Measurement IDs, so with no `gtag` this does nothing.
    * A browser extension can also block the Google tag.
    */
  def trackPageView(title: String): IO[Unit] = IO(sendPageView(title)).handleError(_ => ())

  /** The work of [[trackPageView]], with no `IO`, so that a test can run it. */
  private[service] def sendPageView(title: String): Unit = {
    val gtag = js.Dynamic.global.globalThis.gtag
    if (js.typeOf(gtag) === "function") {
      val _ =
        gtag("event", "page_view", js.Dynamic.literal(page_location = dom.window.location.href, page_title = title))
    }
  }

  private def nextFrame: IO[Unit] =
    IO.async_[Unit] { callback =>
      val _ = dom.window.requestAnimationFrame(_ => callback(().asRight[Throwable]))
    }

  /** Goes to the top of the page and moves the focus to the heading of the page. It waits 2 frames, so that
    * the view of the new page is in the document.
    */
  def focusHeading: IO[Unit] =
    nextFrame *> nextFrame *> IO {
      dom.window.scrollTo(0, 0)
      Option(dom.document.getElementById(Ids.PageTitle)).foreach {
        case element: dom.HTMLElement => element.focus()
        case _ => ()
      }
    }

  /** Moves the focus to the button "Add a company" in the header. */
  def focusAddCompanyButton: IO[Unit] =
    IO {
      Option(dom.document.getElementById(Ids.AddCompanyButton)).foreach {
        case element: dom.HTMLElement => element.focus()
        case _ => ()
      }
    }

  /** Whether the target of an event is the button "Add a company", its menu, or an element inside them. */
  def isInAddCompany(target: dom.EventTarget): Boolean =
    (Option(dom.document.getElementById(Ids.AddCompany)), Option(target)) match {
      case (Some(group), Some(node: dom.Node)) => group.contains(node)
      case _ => false
    }
}
