package scalausers.gen

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import scalausers.site.{Site, Theme}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

/** Checks of the style sheet of the site, `static/styles/main.css`, for the themes. */
object StylesSpec extends Properties {

  override def tests: List[Test] = List(
    example("the dark colors are for the dark theme, and for the system theme when the system is dark", darkColors),
    example("the Built with Scala 3 badge shows on a wide screen and hides on a narrow screen", badge),
  )

  /** The root folder of the repository: the first folder, from the working folder up, that has `static/styles`. */
  private def repositoryRoot: Either[String, Path] = {
    val start = Paths.get("").toAbsolutePath
    Iterator
      .iterate(Option(start))(_.flatMap(path => Option(path.getParent)))
      .takeWhile(_.nonEmpty)
      .flatten
      .find(path => Files.isDirectory(path.resolve("static").resolve("styles")))
      .toRight(s"No folder with static/styles from ${start.toString} up")
  }

  private lazy val styles: Either[String, String] =
    for {
      root <- repositoryRoot
      file = root.resolve("static").resolve("styles").resolve("main.css")
      text <- Either
                .catchNonFatal(new String(Files.readAllBytes(file), StandardCharsets.UTF_8))
                .leftMap(error => s"Cannot read ${file.toString}: ${error.toString}")
    } yield text

  private def selector(theme: Theme): String = s""":root[${Site.ThemeAttribute}="${Theme.slug(theme)}"]"""

  /** The selectors of the first rule inside `@media (prefers-color-scheme: dark)`. */
  private def systemDarkSelectors(css: String): List[String] = {
    val media = "@media (prefers-color-scheme: dark) {"
    val start = css.indexOf(media)
    if (start < 0) Nil
    else {
      val afterMedia = start + media.length
      css.substring(afterMedia, css.indexOf("{", afterMedia)).split(',').toList.map(_.trim)
    }
  }

  def darkColors: Result =
    styles match {
      case Right(css) =>
        Result.all(
          List(
            Result.assert(css.contains(selector(Theme.Dark) + " {")).log("the dark theme"),
            systemDarkSelectors(css) ==== List(s":root:not([${Site.ThemeAttribute}])", selector(Theme.System)),
          )
        )
      case Left(error) => Result.failure.log(error)
    }

  /** The text of the media query for the narrow screen, up to the next media query. */
  private def narrowScreen(css: String): String = {
    val media = "@media (max-width: 640px) {"
    val start = css.indexOf(media)
    if (start < 0) ""
    else {
      val next = css.indexOf("@media", start + media.length)
      css.substring(start, if (next < 0) css.length else next)
    }
  }

  def badge: Result =
    styles match {
      case Right(css) =>
        val narrow = narrowScreen(css)
        Result.all(
          List(
            Result.assert(css.contains(".built-with {\n  display: inline-flex;")).log("the badge shows"),
            Result.assert(narrow.contains(".built-with {\n    display: none;")).log(narrow),
          )
        )
      case Left(error) => Result.failure.log(error)
    }
}
