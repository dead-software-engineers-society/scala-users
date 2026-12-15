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
    example(
      "the Built with Scala 3 badge shows its text on a wide screen, and the Scala logo on the right of the first row on a narrow screen",
      badge
    ),
    example(
      "the header has two rows from 641px to 1150px: the name, the badge and the theme buttons, then the views and the button \"Add a company\"",
      tabletHeader
    ),
    example(
      "the button \"Add a company\" is an outlined button with its icons at every width, and on a phone it has the full width in the third row of the header",
      addCompanyButton
    ),
    example(
      "the menu of \"Add a company\" shows under its button and over the page, and is not in the layout when it is hidden",
      addCompanyMenu
    ),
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

  /** The text of the media query `media`, up to the next media query, or "" when there is no such media query. */
  private def mediaBlock(css: String, media: String): String = {
    val start = css.indexOf(media)
    if (start < 0) ""
    else {
      val next = css.indexOf("@media", start + media.length)
      css.substring(start, if (next < 0) css.length else next)
    }
  }

  /** The text of the media query for the narrow screen, up to the next media query. */
  private def narrowScreen(css: String): String = mediaBlock(css, "@media (max-width: 640px) {")

  /** The text of the media query for a tablet or a narrow window, up to the next media query. */
  private def tabletScreen(css: String): String = mediaBlock(css, "@media (min-width: 641px) and (max-width: 1150px) {")

  /** The declarations of the rule that has only the selector `name`, with the indentation `indent`, if there is one. */
  private def declarations(css: String, indent: String, name: String): Option[String] = {
    val head  = s"\n$indent$name {\n"
    val start = css.indexOf(head)
    Option.when(start >= 0) {
      val body = start + head.length
      css.substring(body, css.indexOf(s"\n$indent}", body))
    }
  }

  private def has(rule: Option[String], declaration: String): Result =
    Result.assert(rule.exists(_.contains(declaration))).log(s"$declaration in $rule")

  def badge: Result =
    styles match {
      case Right(css) =>
        val narrow                = narrowScreen(css)
        def wide(name: String)    = declarations(css, "", name)
        def onPhone(name: String) = declarations(narrow, "  ", name)
        Result.all(
          List(
            has(wide(".built-with"), "display: inline-flex;"),
            has(wide(".built-with-logo"), "display: none;"),
            Result.assert(!narrow.contains(".built-with {\n    display: none;")).log(narrow),
            has(onPhone(".built-with"), "width: 28px;"),
            has(onPhone(".built-with"), "height: 28px;"),
            has(onPhone(".built-with"), "margin-left: auto;"),
            has(onPhone(".built-with"), "background: var(--accent);"),
            has(onPhone(".built-with .built-with-mark"), "display: none;"),
            has(onPhone(".built-with-logo"), "display: block;"),
            has(onPhone(".built-with-text"), "clip-path: inset(50%);"),
            has(onPhone(".top-right"), "display: contents;"),
            has(onPhone(".top .wrap"), "gap: 4px 8px;"),
            has(onPhone(".brand"), "gap: 8px;"),
            has(onPhone(".theme-btn"), "width: 30px;"),
          )
        )
      case Left(error) => Result.failure.log(error)
    }

  def tabletHeader: Result =
    styles match {
      case Right(css) =>
        def onTablet(name: String) = declarations(tabletScreen(css), "  ", name)
        Result.all(
          List(
            has(onTablet(".top .wrap"), "height: auto;"),
            has(onTablet(".top .wrap"), "flex-wrap: wrap;"),
            has(onTablet(".top .wrap::before"), "order: 2;"),
            has(onTablet(".top .wrap::before"), "flex-basis: 100%;"),
            has(onTablet(".top-right"), "display: contents;"),
            has(onTablet(".theme-switch"), "order: 1;"),
            has(onTablet(".theme-switch"), "margin-left: auto;"),
            has(onTablet(".views"), "order: 3;"),
            has(onTablet(".add"), "order: 4;"),
            has(onTablet(".add"), "margin-left: auto;"),
            Result.assert(!tabletScreen(css).contains(".built-with")).log("the badge keeps its sentence on a tablet"),
          )
        )
      case Left(error) => Result.failure.log(error)
    }

  def addCompanyButton: Result =
    styles match {
      case Right(css) =>
        val narrow                = narrowScreen(css)
        def wide(name: String)    = declarations(css, "", name)
        def onPhone(name: String) = declarations(narrow, "  ", name)
        Result.all(
          List(
            has(wide(".gh"), "display: flex;"),
            has(wide(".gh"), "height: 40px;"),
            has(wide(".gh"), "padding: 0 14px;"),
            has(wide(".gh"), "border: 1.5px solid var(--accent);"),
            has(wide(".gh"), "color: var(--accent-ink);"),
            has(wide(".gh"), "font-size: 15px;"),
            has(wide(".gh"), "flex: none;"),
            // The button is a `button`, so it needs the look of the link that it replaces.
            has(wide(".gh"), "background: transparent;"),
            has(wide(".gh"), "font: inherit;"),
            has(wide(".gh"), "cursor: pointer;"),
            has(wide(".add"), "flex: none;"),
            Result.assert(!css.contains(".gh .icon {\n  display: none;")).log("the icons show at every width"),
            Result.assert(!onPhone(".gh").exists(_.contains("display: none;"))).log(onPhone(".gh").toString),
            has(onPhone(".top-right"), "display: contents;"),
            has(onPhone(".add"), "order: 4;"),
            has(onPhone(".add"), "flex: 1 1 100%;"),
            has(onPhone(".gh"), "width: 100%;"),
            has(onPhone(".views"), "order: 3;"),
            Result.assert(!css.contains("max-width: 1220px")).log("one row starts at 1151px, not 1221px"),
          )
        )
      case Left(error) => Result.failure.log(error)
    }

  def addCompanyMenu: Result =
    styles match {
      case Right(css) =>
        def wide(name: String)    = declarations(css, "", name)
        def onPhone(name: String) = declarations(narrowScreen(css), "  ", name)
        Result.all(
          List(
            has(wide(".add"), "position: relative;"),
            has(wide(".add-menu"), "position: absolute;"),
            has(wide(".add-menu"), "top: calc(100% + 6px);"),
            has(wide(".add-menu"), "right: 0;"),
            has(wide(".add-menu"), "z-index: 20;"),
            has(wide(".add-menu[hidden]"), "display: none;"),
            has(wide(".gh[aria-expanded=\"true\"] .chevron"), "transform: rotate(180deg);"),
            has(onPhone(".add-menu"), "left: 0;"),
            has(onPhone(".add-menu"), "width: auto;"),
          )
        )
      case Left(error) => Result.failure.log(error)
    }
}
