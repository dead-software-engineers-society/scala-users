package scalausers.site

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.all.*
import scalausers.model.HttpsUrl

object TechStackSpec extends Properties {

  override def tests: List[Test] = List(
    example("the heading is \"Built with Scala\" and the badge is \"Built with Scala 3\"", texts),
    example("the 5 groups are in the order Language, Web app, Model and data, Tests, Build and hosting", groups),
    example("each group has the tools of the site, and Scala 3 is the first tool", tools),
    example("each tool has a different name and a different https address", addresses),
    example("no tool has a version number, except Scala 3", noVersions),
    example("a number after a space or a dotted number is a version, and a digit in a name is not", versionForms),
  )

  private val allTools: List[Tool] = TechStack.groups.flatMap(TechStack.tools)

  def texts: Result =
    Result.all(
      List(
        TechStack.Heading ==== "Built with Scala",
        TechStack.Badge ==== "Built with Scala 3",
      )
    )

  def groups: Result =
    Result.all(
      List(
        TechStack.groups ==== List(
          ToolGroup.Language,
          ToolGroup.WebApp,
          ToolGroup.ModelAndData,
          ToolGroup.Tests,
          ToolGroup.BuildAndHosting,
        ),
        TechStack.groups.map(TechStack.label) ==== List(
          "Language",
          "Web app",
          "Model and data",
          "Tests",
          "Build and hosting",
        ),
      )
    )

  def tools: Result =
    Result.all(
      List(
        TechStack.groups.map(group => TechStack.tools(group).map(_.name)) ==== List(
          List("Scala 3", "Scala.js"),
          List("Tyrian", "Cats Effect", "scalajs-dom"),
          List("Cats", "Kittens", "circe", "circe-yaml", "refined4s"),
          List("Hedgehog"),
          List("sbt", "Vite", "GitHub Pages"),
        ),
        allTools.headOption.map(_.name) ==== Some("Scala 3"),
      )
    )

  def addresses: Result =
    Result.all(
      List(
        Result.assert(allTools.nonEmpty).log("no tools"),
        allTools.map(_.name).distinct ==== allTools.map(_.name),
        allTools.map(_.url).distinct ==== allTools.map(_.url),
      ) ++ allTools.map(tool =>
        Result.assert(Uri.from(tool.url).flatMap(HttpsUrl.from).isRight).log(s"${tool.name}: ${tool.url}")
      )
    )

  /** A number after a space, for example `Vite 8`, or a dotted number, for example `1.2`. A digit in a name, for
    * example the `4` of `refined4s`, is not a version.
    */
  private def looksVersioned(name: String): Boolean = name.matches(""".*(\s\d|\d\.\d).*""")

  def noVersions: Result =
    Result.all(
      Result.assert(allTools.nonEmpty).log("no tools") ::
        allTools
          .filterNot(_.name === "Scala 3")
          .map(tool => Result.assert(!looksVersioned(tool.name)).log(tool.name))
    )

  def versionForms: Result =
    Result.all(
      List(
        Result.assert(looksVersioned("Scala 3")).log("Scala 3"),
        Result.assert(looksVersioned("Vite 8")).log("Vite 8"),
        Result.assert(looksVersioned("Tyrian 0.30.0-M6")).log("Tyrian 0.30.0-M6"),
        Result.assert(looksVersioned("cats-1.2")).log("cats-1.2"),
        Result.assert(!looksVersioned("refined4s")).log("refined4s"),
        Result.assert(!looksVersioned("Cats Effect")).log("Cats Effect"),
      )
    )
}
