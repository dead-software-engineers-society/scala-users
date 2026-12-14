package scalausers.site

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.all.*
import scalausers.model.HttpsUrl

object TechStackSpec extends Properties {

  override def tests: List[Test] = List(
    example("the heading, the badge and the footer line say that this site is built with Scala", texts),
    example("the page says that it is about the website and not about the companies", pageTexts),
    example("each tool and the source have a purpose that is one sentence", purposes),
    example("the parts go from the data file through gen, core and web to the hosting", parts),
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
        TechStack.Heading ==== "This site is built with Scala",
        TechStack.Badge ==== "This site is built with Scala 3",
        TechStack.FooterLine ==== "This website is built with Scala 3.",
        TechStack.FooterDetail ==== "Its code runs on the JVM and, with Scala.js, in your browser.",
        TechStack.MoreLink ==== "How this site is built",
      )
    )

  def pageTexts: Result =
    Result.all(
      List(
        TechStack.Eyebrow ==== "About this website",
        Result
          .assert(TechStack.Intro.startsWith("The Scala Users website itself is written in Scala 3."))
          .log(TechStack.Intro),
        Result.assert(TechStack.Note.startsWith("This page is about the website.")).log(TechStack.Note),
        Result.assert(TechStack.Note.contains("companies")).log(TechStack.Note),
        TechStack.StackHeading ==== "The tech stack",
        TechStack.PartsHeading ==== "How the parts fit",
        TechStack.Source.name ==== s"${Site.Title} on GitHub",
        TechStack.Source.url ==== Site.RepositoryUrl,
      )
    )

  private def isSentence(text: String): Boolean =
    text.headOption.exists(_.isUpper) && text.endsWith(".") && !text.endsWith("..") && text.trim === text

  def purposes: Result =
    Result.all(
      (TechStack.Source :: allTools).map(tool =>
        Result.assert(isSentence(tool.purpose)).log(s"${tool.name}: ${tool.purpose}")
      )
    )

  def parts: Result =
    Result.all(
      (TechStack.parts.map(_.name) ==== List("companies.yaml", "gen", "core", "web", "Vite and GitHub Pages")) ::
        TechStack.parts.map(part => Result.assert(isSentence(part.does)).log(s"${part.name}: ${part.does}"))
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
