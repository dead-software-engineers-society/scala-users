package scalausers.site

import cats.Eq
import cats.derived.*
import refined4s.*
import refined4s.modules.cats.derivation.*
import refined4s.types.all.*

/* The texts and the address of each tool and part are literals, so `NonBlankString` and `Uri` check them at compile
 * time. `HttpsUrl` cannot check a literal at compile time, so `TechStackSpec` checks that each address uses https.
 */

/** The name of a tool, for example `Scala 3`. */
type ToolName = ToolName.Type
object ToolName extends Newtype[NonBlankString], CatsEqShow[NonBlankString]

/** What a tool does in this site, as one sentence. */
type ToolPurpose = ToolPurpose.Type
object ToolPurpose extends Newtype[NonBlankString], CatsEqShow[NonBlankString]

/** The name of a part of the site, for example `gen`. */
type PartName = PartName.Type
object PartName extends Newtype[NonBlankString], CatsEqShow[NonBlankString]

/** What a part of the site does. */
type PartDescription = PartDescription.Type
object PartDescription extends Newtype[NonBlankString], CatsEqShow[NonBlankString]

/** A language, a library or a tool that the site is built with, the address of its project site, and what it does
  * in this site.
  */
final case class Tool(name: ToolName, url: Uri, purpose: ToolPurpose) derives Eq

/** A part of the site in "How the parts fit", in the order in which the data goes through them. */
final case class Part(name: PartName, does: PartDescription) derives Eq

/** The groups of the tech stack, in the order in which the site shows them. */
enum ToolGroup derives Eq {
  case Language
  case WebApp
  case ModelAndData
  case Tests
  case BuildAndHosting
}

/** What the site says about how it is built: the badge in the header, the line in the footer, the page
  * `#/built-with-scala` and the list on the page with no JavaScript. The texts name the site, because the site lists
  * companies that use Scala, and "Built with Scala" alone can read as if it were about them. The tech stack has no
  * version numbers, so it does not get old when a library is updated.
  */
object TechStack {

  /** The heading of the page, and of the list on the page with no JavaScript. */
  val Heading: String = "This site is built with Scala"

  /** The text of the badge in the header. */
  val Badge: String = "This site is built with Scala 3"

  val FooterLine: String   = "This website is built with Scala 3."
  val FooterDetail: String = "Its code runs on the JVM and, with Scala.js, in your browser."

  /** The link from the footer to the page. */
  val MoreLink: String = "How this site is built"

  /** The page: the small line above the heading, the first paragraph and the note. */
  val Eyebrow: String = "About this website"

  val Intro: String =
    "The Scala Users website itself is written in Scala 3. On the JVM, Scala code checks the data and writes the page. " +
      "In your browser, Scala code compiled with Scala.js runs the app. The app has no hand-written JavaScript."

  val Note: String =
    "This page is about the website. The companies in the list use Scala in their own work, " +
      "and this page says nothing about how they use it."

  val StackHeading: String = "The tech stack"
  val PartsHeading: String = "How the parts fit"

  /** The source of the site, as the last card of the tech stack. */
  val Source: Tool = Tool(
    ToolName(NonBlankString("Scala Users on GitHub")),
    Uri("https://github.com/dead-software-engineers-society/scala-users"),
    ToolPurpose(NonBlankString("All the code and the data of this site.")),
  )

  val parts: List[Part] = List(
    Part(
      PartName(NonBlankString("companies.yaml")),
      PartDescription(NonBlankString("The data file. Each company has a public source that shows its Scala use."))
    ),
    Part(
      PartName(NonBlankString("gen")),
      PartDescription(
        NonBlankString(
          "Scala 3 on the JVM. It reads and checks the data file, then writes index.html, main.js, the data for the app and the flags."
        )
      )
    ),
    Part(
      PartName(NonBlankString("core")),
      PartDescription(
        NonBlankString(
          "Scala 3 for the JVM and for Scala.js. The model, the rules of the data, the routes, the search and the map. gen and web both use it."
        )
      ),
    ),
    Part(
      PartName(NonBlankString("web")),
      PartDescription(NonBlankString("Scala 3 with Scala.js and Tyrian. The app that runs in your browser."))
    ),
    Part(
      PartName(NonBlankString("Vite and GitHub Pages")),
      PartDescription(NonBlankString("Vite bundles the app and the page, and GitHub Pages hosts the site."))
    ),
  )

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
        Tool(
          ToolName(NonBlankString("Scala 3")),
          Uri("https://www.scala-lang.org/"),
          ToolPurpose(NonBlankString("The language of all the code of the site."))
        ),
        Tool(
          ToolName(NonBlankString("Scala.js")),
          Uri("https://www.scala-js.org/"),
          ToolPurpose(NonBlankString("Compiles the app to JavaScript for the browser."))
        ),
      )
    case ToolGroup.WebApp =>
      List(
        Tool(
          ToolName(NonBlankString("Tyrian")),
          Uri("https://tyrian.indigoengine.io/"),
          ToolPurpose(NonBlankString("The views and the update logic of the app."))
        ),
        Tool(
          ToolName(NonBlankString("Cats Effect")),
          Uri("https://typelevel.org/cats-effect/"),
          ToolPurpose(NonBlankString("Loads the data and runs the side effects of the app."))
        ),
        Tool(
          ToolName(NonBlankString("scalajs-dom")),
          Uri("https://scala-js.github.io/scala-js-dom/"),
          ToolPurpose(NonBlankString("Typed access to the browser."))
        ),
      )
    case ToolGroup.ModelAndData =>
      List(
        Tool(
          ToolName(NonBlankString("Cats")),
          Uri("https://typelevel.org/cats/"),
          ToolPurpose(NonBlankString("Type classes, for example Eq and Show."))
        ),
        Tool(
          ToolName(NonBlankString("Kittens")),
          Uri("https://github.com/typelevel/kittens"),
          ToolPurpose(NonBlankString("Derives the type class instances, for example with derives Eq."))
        ),
        Tool(
          ToolName(NonBlankString("circe")),
          Uri("https://circe.io/circe/"),
          ToolPurpose(NonBlankString("Decodes the data, and encodes the JSON that the app loads."))
        ),
        Tool(
          ToolName(NonBlankString("circe-yaml")),
          Uri("https://github.com/circe/circe-yaml"),
          ToolPurpose(NonBlankString("Reads the YAML data file."))
        ),
        Tool(
          ToolName(NonBlankString("refined4s")),
          Uri("https://refined4s.kevinly.dev/"),
          ToolPurpose(NonBlankString("Types that reject data that is not valid."))
        ),
      )
    case ToolGroup.Tests =>
      List(
        Tool(
          ToolName(NonBlankString("Hedgehog")),
          Uri("https://hedgehogqa.github.io/scala-hedgehog/"),
          ToolPurpose(NonBlankString("Property-based tests."))
        )
      )
    case ToolGroup.BuildAndHosting =>
      List(
        Tool(
          ToolName(NonBlankString("sbt")),
          Uri("https://www.scala-sbt.org/"),
          ToolPurpose(NonBlankString("Builds and tests the Scala code."))
        ),
        Tool(
          ToolName(NonBlankString("Vite")),
          Uri("https://vite.dev/"),
          ToolPurpose(NonBlankString("Bundles the site."))
        ),
        Tool(
          ToolName(NonBlankString("GitHub Pages")),
          Uri("https://pages.github.com/"),
          ToolPurpose(NonBlankString("Hosts the site."))
        ),
      )
  }
}
