package scalausers.site

import cats.Eq
import cats.derived.*

/** A language, a library or a tool that the site is built with, the address of its project site, and what it does
  * in this site, as one sentence.
  */
final case class Tool(name: String, url: String, purpose: String) derives Eq

/** A part of the site in "How the parts fit", in the order in which the data goes through them. */
final case class Part(name: String, does: String) derives Eq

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
  val Source: Tool = Tool(s"${Site.Title} on GitHub", Site.RepositoryUrl, "All the code and the data of this site.")

  val parts: List[Part] = List(
    Part("companies.yaml", "The data file. Each company has a public source that shows its Scala use."),
    Part(
      "gen",
      "Scala 3 on the JVM. It reads and checks the data file, then writes index.html, main.js, the data for the app and the flags."
    ),
    Part(
      "core",
      "Scala 3 for the JVM and for Scala.js. The model, the rules of the data, the routes, the search and the map. " +
        "gen and web both use it."
    ),
    Part("web", "Scala 3 with Scala.js and Tyrian. The app that runs in your browser."),
    Part("Vite and GitHub Pages", "Vite bundles the app and the page, and GitHub Pages hosts the site."),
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
        Tool("Scala 3", "https://www.scala-lang.org/", "The language of all the code of the site."),
        Tool("Scala.js", "https://www.scala-js.org/", "Compiles the app to JavaScript for the browser."),
      )
    case ToolGroup.WebApp =>
      List(
        Tool("Tyrian", "https://tyrian.indigoengine.io/", "The views and the update logic of the app."),
        Tool(
          "Cats Effect",
          "https://typelevel.org/cats-effect/",
          "Loads the data and runs the side effects of the app."
        ),
        Tool("scalajs-dom", "https://scala-js.github.io/scala-js-dom/", "Typed access to the browser."),
      )
    case ToolGroup.ModelAndData =>
      List(
        Tool("Cats", "https://typelevel.org/cats/", "Type classes, for example Eq and Show."),
        Tool(
          "Kittens",
          "https://github.com/typelevel/kittens",
          "Derives the type class instances, for example with derives Eq."
        ),
        Tool("circe", "https://circe.io/circe/", "Decodes the data, and encodes the JSON that the app loads."),
        Tool("circe-yaml", "https://github.com/circe/circe-yaml", "Reads the YAML data file."),
        Tool("refined4s", "https://refined4s.kevinly.dev/", "Types that reject data that is not valid."),
      )
    case ToolGroup.Tests =>
      List(Tool("Hedgehog", "https://hedgehogqa.github.io/scala-hedgehog/", "Property-based tests."))
    case ToolGroup.BuildAndHosting =>
      List(
        Tool("sbt", "https://www.scala-sbt.org/", "Builds and tests the Scala code."),
        Tool("Vite", "https://vite.dev/", "Bundles the site."),
        Tool("GitHub Pages", "https://pages.github.com/", "Hosts the site."),
      )
  }
}
