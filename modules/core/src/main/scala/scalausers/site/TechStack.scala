package scalausers.site

import cats.Eq
import cats.derived.*
import refined4s.*
import refined4s.modules.cats.derivation.*
import refined4s.modules.extras.derivation.*
import refined4s.modules.extras.derivation.types.all.given
import refined4s.types.all.*

/* The texts and the address of each tool and part are literals, so `NonBlankString` and `Uri` check them at compile
 * time. `HttpsUrl` cannot check a literal at compile time, so `TechStackSpec` checks that each address uses https.
 */

/** A language, a library or a tool that the site is built with, the address of its project site, and what it does
  * in this site.
  */
final case class Tool(name: Tool.Name, url: Uri, purpose: Tool.Purpose) derives Eq

object Tool {

  /** The name of a tool, for example `Scala 3`. */
  type Name = Name.Type
  object Name extends Newtype[NonBlankString], CatsEqShow[NonBlankString], ExtrasRender[NonBlankString]

  /** What a tool does in this site, as one sentence. */
  type Purpose = Purpose.Type
  object Purpose extends Newtype[NonBlankString], CatsEqShow[NonBlankString], ExtrasRender[NonBlankString]
}

/** A part of the site in "How the parts fit", in the order in which the data goes through them. */
final case class Part(name: Part.Name, does: Part.Description) derives Eq

object Part {

  /** The name of a part of the site, for example `gen`. */
  type Name = Name.Type
  object Name extends Newtype[NonBlankString], CatsEqShow[NonBlankString], ExtrasRender[NonBlankString]

  /** What a part of the site does. */
  type Description = Description.Type
  object Description extends Newtype[NonBlankString], CatsEqShow[NonBlankString], ExtrasRender[NonBlankString]
}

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
    Tool.Name(NonBlankString("Scala Users on GitHub")),
    Site.RepositoryUrl,
    Tool.Purpose(NonBlankString("All the code and the data of this site.")),
  )

  val parts: List[Part] = List(
    Part(
      Part.Name(NonBlankString("companies.yaml")),
      Part.Description(NonBlankString("The data file. Each company has a public source that shows its Scala use."))
    ),
    Part(
      Part.Name(NonBlankString("gen")),
      Part.Description(
        NonBlankString(
          "Scala 3 on the JVM. It reads and checks the data file, then writes index.html, main.js, the data for the app and the flags."
        )
      )
    ),
    Part(
      Part.Name(NonBlankString("core")),
      Part.Description(
        NonBlankString(
          "Scala 3 for the JVM and for Scala.js. The model, the rules of the data, the routes, the search and the map. gen and web both use it."
        )
      ),
    ),
    Part(
      Part.Name(NonBlankString("web")),
      Part.Description(NonBlankString("Scala 3 with Scala.js and Tyrian. The app that runs in your browser."))
    ),
    Part(
      Part.Name(NonBlankString("Vite and GitHub Pages")),
      Part.Description(NonBlankString("Vite bundles the app and the page, and GitHub Pages hosts the site."))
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
          Tool.Name(NonBlankString("Scala 3")),
          Uri("https://www.scala-lang.org/"),
          Tool.Purpose(NonBlankString("The language of all the code of the site."))
        ),
        Tool(
          Tool.Name(NonBlankString("Scala.js")),
          Uri("https://www.scala-js.org/"),
          Tool.Purpose(NonBlankString("Compiles the app to JavaScript for the browser."))
        ),
      )
    case ToolGroup.WebApp =>
      List(
        Tool(
          Tool.Name(NonBlankString("Tyrian")),
          Uri("https://tyrian.indigoengine.io/"),
          Tool.Purpose(NonBlankString("The views and the update logic of the app."))
        ),
        Tool(
          Tool.Name(NonBlankString("Cats Effect")),
          Uri("https://typelevel.org/cats-effect/"),
          Tool.Purpose(NonBlankString("Loads the data and runs the side effects of the app."))
        ),
        Tool(
          Tool.Name(NonBlankString("scalajs-dom")),
          Uri("https://scala-js.github.io/scala-js-dom/"),
          Tool.Purpose(NonBlankString("Typed access to the browser."))
        ),
      )
    case ToolGroup.ModelAndData =>
      List(
        Tool(
          Tool.Name(NonBlankString("Cats")),
          Uri("https://typelevel.org/cats/"),
          Tool.Purpose(NonBlankString("Type classes, for example Eq and Show."))
        ),
        Tool(
          Tool.Name(NonBlankString("Kittens")),
          Uri("https://github.com/typelevel/kittens"),
          Tool.Purpose(NonBlankString("Derives the type class instances, for example with derives Eq."))
        ),
        Tool(
          Tool.Name(NonBlankString("circe")),
          Uri("https://circe.io/circe/"),
          Tool.Purpose(NonBlankString("Decodes the data, and encodes the JSON that the app loads."))
        ),
        Tool(
          Tool.Name(NonBlankString("circe-yaml")),
          Uri("https://github.com/circe/circe-yaml"),
          Tool.Purpose(NonBlankString("Reads the YAML data file."))
        ),
        Tool(
          Tool.Name(NonBlankString("refined4s")),
          Uri("https://refined4s.kevinly.dev/"),
          Tool.Purpose(NonBlankString("Types that reject data that is not valid."))
        ),
        Tool(
          Tool.Name(NonBlankString("extras")),
          Uri("https://extras.kevinly.dev/"),
          Tool.Purpose(NonBlankString("Turns the typed values into the text on the page, with the Render type class."))
        ),
      )
    case ToolGroup.Tests =>
      List(
        Tool(
          Tool.Name(NonBlankString("Hedgehog")),
          Uri("https://hedgehogqa.github.io/scala-hedgehog/"),
          Tool.Purpose(NonBlankString("Property-based tests."))
        )
      )
    case ToolGroup.BuildAndHosting =>
      List(
        Tool(
          Tool.Name(NonBlankString("sbt")),
          Uri("https://www.scala-sbt.org/"),
          Tool.Purpose(NonBlankString("Builds and tests the Scala code."))
        ),
        Tool(
          Tool.Name(NonBlankString("Vite")),
          Uri("https://vite.dev/"),
          Tool.Purpose(NonBlankString("Bundles the site."))
        ),
        Tool(
          Tool.Name(NonBlankString("GitHub Pages")),
          Uri("https://pages.github.com/"),
          Tool.Purpose(NonBlankString("Hosts the site."))
        ),
      )
  }
}
