package scalausers.site

import cats.Eq
import cats.derived.*

/** A language, a library or a tool that the site is built with, and the address of its project site. */
final case class Tool(name: String, url: String) derives Eq

/** The groups of the tech stack, in the order in which the site shows them. */
enum ToolGroup derives Eq {
  case Language
  case WebApp
  case ModelAndData
  case Tests
  case BuildAndHosting
}

/** The tech stack of the site, for the "Built with Scala" section of the footer and of the page with no
  * JavaScript. It has no version numbers, so it does not get old when a library is updated.
  */
object TechStack {

  val Heading: String = "Built with Scala"

  /** The text of the badge in the header. */
  val Badge: String = "Built with Scala 3"

  val groups: List[ToolGroup] =
    List(ToolGroup.Language, ToolGroup.WebApp, ToolGroup.ModelAndData, ToolGroup.Tests, ToolGroup.BuildAndHosting)

  def label(group: ToolGroup): String = group match {
    case ToolGroup.Language => "Language"
    case ToolGroup.WebApp => "Web app"
    case ToolGroup.ModelAndData => "Model and data"
    case ToolGroup.Tests => "Tests"
    case ToolGroup.BuildAndHosting => "Build and hosting"
  }

  def tools(group: ToolGroup): List[Tool] = group match {
    case ToolGroup.Language =>
      List(
        Tool("Scala 3", "https://www.scala-lang.org/"),
        Tool("Scala.js", "https://www.scala-js.org/"),
      )
    case ToolGroup.WebApp =>
      List(
        Tool("Tyrian", "https://tyrian.indigoengine.io/"),
        Tool("Cats Effect", "https://typelevel.org/cats-effect/"),
        Tool("scalajs-dom", "https://scala-js.github.io/scala-js-dom/"),
      )
    case ToolGroup.ModelAndData =>
      List(
        Tool("Cats", "https://typelevel.org/cats/"),
        Tool("Kittens", "https://github.com/typelevel/kittens"),
        Tool("circe", "https://circe.io/circe/"),
        Tool("circe-yaml", "https://github.com/circe/circe-yaml"),
        Tool("refined4s", "https://refined4s.kevinly.dev/"),
      )
    case ToolGroup.Tests =>
      List(Tool("Hedgehog", "https://hedgehogqa.github.io/scala-hedgehog/"))
    case ToolGroup.BuildAndHosting =>
      List(
        Tool("sbt", "https://www.scala-sbt.org/"),
        Tool("Vite", "https://vite.dev/"),
        Tool("GitHub Pages", "https://pages.github.com/"),
      )
  }
}
