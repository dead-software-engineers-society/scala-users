package scalausers.site

import cats.syntax.all.*
import cats.{Eq, Show}
import extras.render.Render
import extras.render.syntax.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.all.*
import scala.compiletime.testing.typeChecks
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
    example("a blank text and a malformed URI of a tool or a part do not compile", compileChecks),
    property("the newtypes of a tool and a part: value, toValue, Eq, Show and Render use the text", newtypes),
    example("render of each name and text on the page is its text", renderOnThePage),
  )

  private val allTools: List[Tool] = TechStack.groups.flatMap(TechStack.tools)

  private def nameOf(tool: Tool): String    = tool.name.toValue
  private def urlOf(tool: Tool): String     = tool.url.value
  private def purposeOf(tool: Tool): String = tool.purpose.toValue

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
        nameOf(TechStack.Source) ==== s"${Site.Title} on GitHub",
        TechStack.Source.url ==== Site.RepositoryUrl,
      )
    )

  private def isSentence(text: String): Boolean =
    text.headOption.exists(_.isUpper) && text.endsWith(".") && !text.endsWith("..") && text.trim === text

  def purposes: Result =
    Result.all(
      (TechStack.Source :: allTools).map(tool =>
        Result.assert(isSentence(purposeOf(tool))).log(s"${nameOf(tool)}: ${purposeOf(tool)}")
      )
    )

  def parts: Result =
    Result.all(
      (TechStack.parts.map(part => part.name.toValue) ==== List(
        "companies.yaml",
        "gen",
        "core",
        "web",
        "Vite and GitHub Pages"
      )) ::
        TechStack.parts.map { part =>
          val does = part.does.toValue
          Result.assert(isSentence(does)).log(s"${part.name.toValue}: $does")
        }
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
        TechStack.groups.map(group => TechStack.tools(group).map(nameOf)) ==== List(
          List("Scala 3", "Scala.js"),
          List("Tyrian", "Cats Effect", "scalajs-dom"),
          List("Cats", "Kittens", "circe", "circe-yaml", "refined4s", "extras"),
          List("Hedgehog"),
          List("sbt", "Vite", "GitHub Pages"),
        ),
        allTools.headOption.map(nameOf) ==== Some("Scala 3"),
      )
    )

  def addresses: Result =
    Result.all(
      List(
        Result.assert(allTools.nonEmpty).log("no tools"),
        allTools.map(nameOf).distinct ==== allTools.map(nameOf),
        allTools.map(urlOf).distinct ==== allTools.map(urlOf),
      ) ++ allTools.map(tool => Result.assert(HttpsUrl.from(tool.url).isRight).log(s"${nameOf(tool)}: ${urlOf(tool)}"))
    )

  /** A number after a space, for example `Vite 8`, or a dotted number, for example `1.2`. A digit in a name, for
    * example the `4` of `refined4s`, is not a version.
    */
  private def looksVersioned(name: String): Boolean = name.matches(""".*(\s\d|\d\.\d).*""")

  def noVersions: Result =
    Result.all(
      Result.assert(allTools.nonEmpty).log("no tools") ::
        allTools
          .filterNot(tool => nameOf(tool) === "Scala 3")
          .map(tool => Result.assert(!looksVersioned(nameOf(tool))).log(nameOf(tool)))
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

  def compileChecks: Result =
    Result.all(
      List(
        // The valid forms compile, so a failure below is for the reason that the test names.
        Result.assert(typeChecks("""Tool.Name(NonBlankString("Scala 3"))""")).log("valid Tool.Name"),
        Result.assert(typeChecks("""Tool.Purpose(NonBlankString("Bundles the site."))""")).log("valid Tool.Purpose"),
        Result.assert(typeChecks("""Part.Name(NonBlankString("gen"))""")).log("valid Part.Name"),
        Result
          .assert(typeChecks("""Part.Description(NonBlankString("Hosts the site."))"""))
          .log("valid Part.Description"),
        Result.assert(typeChecks("""Uri("https://vite.dev/")""")).log("valid Uri"),
        Result.assert(!typeChecks("""Tool.Name(NonBlankString(" "))""")).log("blank Tool.Name"),
        Result.assert(!typeChecks("""Tool.Purpose(NonBlankString(""))""")).log("empty Tool.Purpose"),
        Result.assert(!typeChecks("""Part.Name(NonBlankString("  "))""")).log("blank Part.Name"),
        Result.assert(!typeChecks("""Part.Description(NonBlankString(""))""")).log("empty Part.Description"),
        Result.assert(!typeChecks("""Uri("https://exa mple.com/")""")).log("malformed Uri"),
        // A name is not a URL, and a URL is not a name.
        Result
          .assert(
            !typeChecks(
              """Tool(Uri("https://vite.dev/"), Tool.Name(NonBlankString("Vite")), Tool.Purpose(NonBlankString("Bundles the site.")))"""
            )
          )
          .log("swapped name and URL"),
      )
    )

  /** `value` gives the `NonBlankString`, `toValue` gives the `String` in it, and `Eq`, `Show` and `Render` act as
    * the instances of the `String`.
    */
  private def newtype[A: Eq: Show: Render](
    make: NonBlankString => A,
    valueOf: A => NonBlankString,
    toValue: A => String
  )(
    x: String,
    y: String,
  ): Result = {
    val a = make(NonBlankString.unsafeFrom(x))
    val b = make(NonBlankString.unsafeFrom(y))
    Result.all(
      List(
        valueOf(a).value ==== x,
        toValue(a) ==== x,
        (a === b) ==== (x === y),
        a.show ==== x,
        a.render ==== x,
      )
    )
  }

  def newtypes: Property =
    for {
      x <- scalausers.Gens.genWords(3).log("x")
      y <- Gen.choice1(scalausers.Gens.genWords(3), Gen.constant(x)).log("y")
    } yield Result.all(
      List(
        newtype(Tool.Name(_), _.value, _.toValue)(x, y),
        newtype(Tool.Purpose(_), _.value, _.toValue)(x, y),
        newtype(Part.Name(_), _.value, _.toValue)(x, y),
        newtype(Part.Description(_), _.value, _.toValue)(x, y),
      )
    )

  def renderOnThePage: Result =
    Result.all(
      (TechStack.Source :: allTools).flatMap(tool =>
        List(tool.name.render ==== nameOf(tool), tool.purpose.render ==== purposeOf(tool))
      ) ++
        TechStack
          .parts
          .flatMap(part => List(part.name.render ==== part.name.toValue, part.does.render ==== part.does.toValue))
    )
}
