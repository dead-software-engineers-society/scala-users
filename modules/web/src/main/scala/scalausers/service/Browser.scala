package scalausers.service

import cats.effect.IO
import cats.syntax.all.*
import org.scalajs.dom
import scalausers.site.{Site, Theme}
import scalausers.view.Ids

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

  private def nextFrame: IO[Unit] =
    IO.async_[Unit] { callback =>
      val _ = dom.window.requestAnimationFrame(_ => callback(().asRight[Throwable]))
    }

  private def focus(elementId: String): Unit =
    Option(dom.document.getElementById(elementId)).foreach {
      case element: dom.HTMLElement => element.focus()
      case _ => ()
    }

  /** Goes to the top of the page and moves the focus to the heading of the page. It waits 2 frames, so that
    * the view of the new page is in the document.
    */
  def focusHeading: IO[Unit] =
    nextFrame *> nextFrame *> IO {
      dom.window.scrollTo(0, 0)
      focus(Ids.PageTitle)
    }

  /** Moves the focus to the heading of the "Built with Scala" section of the footer. The browser scrolls to it.
    * The footer is on each page, so there is nothing to wait for.
    */
  def focusBuiltWith: IO[Unit] = IO(focus(Ids.BuiltWithTitle))
}
