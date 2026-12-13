package scalausers.view

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import scalausers.WebGens
import scalausers.app.{Arrival, DataState, LoadError, Model, Msg, Page}
import scalausers.directory.Query
import scalausers.model.Continent
import scalausers.router.Route
import scalausers.site.{Site, TechStack, Theme}

object LayoutSpec extends Properties {

  override def tests: List[Test] = List(
    property("each page has the root of the app, one main element and one h1 that can get the focus", shell),
    property("the header has the name of the site as a link to all companies, and the 3 views", header),
    example("the link of the view that shows has aria-current", currentView),
    property(
      "the theme group has a button for each theme, only the current one is pressed, and a click chooses its theme",
      themeButtons
    ),
    property("the first element is the skip button, and a click moves the focus to the content", skipButton),
    property("each link to another site opens in a new tab, says so, and has rel noopener noreferrer", externalLinks),
    property("each link with no target is a link of the site", internalLinks),
    property("each image has an alt attribute", images),
    property("the footer explains the 2 statuses and links the repository", footer),
    property(
      "the header has the Built with Scala 3 badge after the name of the site, and a click shows the stack",
      badge
    ),
    property(
      "the Built with Scala section of the footer has a heading, a heading for each group and a link for each tool",
      builtWith
    ),
    property("the header link to add a company opens the issue form on GitHub", addCompanyLink),
    example("while the data loads, the page says so", loading),
    example("when the data did not load, the page shows the reason as an alert", failed),
  )

  def shell: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val html = Rendered.html(model)
      val h1   = Rendered.named(model, "h1")
      Result.all(
        List(
          Result.assert(html.startsWith(s"""<div id="${Ids.App}">""")).log(html.take(40)),
          Rendered.named(model, "main").map(Rendered.attribute(_, "id")) ==== List(Some(Ids.Main)),
          h1.map(Rendered.attribute(_, "id")) ==== List(Some(Ids.PageTitle)),
          h1.map(Rendered.attribute(_, "tabindex")) ==== List(Some("-1")),
          Rendered.named(model, "header").length ==== 1,
          Rendered.named(model, "footer").length ==== 1,
        )
      )
    }

  def header: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val navs  = Rendered.named(model, "nav").filter(Rendered.hasClass(_, "views"))
      val links = navs.flatMap(Rendered.elements).filter(_.name === "a")
      val brand = Rendered.named(model, "a").filter(Rendered.hasClass(_, "brand"))
      Result.all(
        List(
          navs.map(Rendered.attribute(_, "aria-label")) ==== List(Some("Views")),
          links.map(Rendered.textOf) ==== List("All companies", "Continents", "Countries"),
          links.map(Rendered.attribute(_, "href")) ==== List(Some("#/"), Some("#/continents"), Some("#/countries")),
          brand.map(Rendered.attribute(_, "href")) ==== List(Some("#/")),
          brand.map(Rendered.textOf) ==== List(Site.Title),
        )
      )
    }

  def currentView: Result = {
    def current(page: Page): List[Option[String]] =
      Rendered
        .named(WebGens.sampleModel(Route.All).copy(page = page), "nav")
        .filter(Rendered.hasClass(_, "views"))
        .flatMap(Rendered.elements)
        .filter(_.name === "a")
        .map(Rendered.attribute(_, "aria-current"))
    Result.all(
      List(
        current(Page.Known(Route.All)) ==== List(Some("page"), None, None),
        current(Page.Known(Route.Continents)) ==== List(None, Some("page"), None),
        current(Page.Known(Route.ContinentOf(Continent.Asia))) ==== List(None, Some("true"), None),
        current(Page.Known(Route.Countries)) ==== List(None, None, Some("page")),
        current(Page.Known(Route.CountryOf(WebGens.au))) ==== List(None, None, Some("true")),
        current(Page.NotFound("#/x")) ==== List(None, None, None),
      )
    )
  }

  def themeButtons: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val groups  = Rendered.all(model).filter(Rendered.hasClass(_, "theme-switch"))
      val buttons = groups.flatMap(Rendered.elements).filter(_.name === "button")
      Result.all(
        List(
          groups.map(Rendered.attribute(_, "role")) ==== List(Some("group")),
          groups.map(Rendered.attribute(_, "aria-label")) ==== List(Some("Theme")),
          buttons.map(Rendered.attribute(_, "aria-label")) ==== List(
            Some("System theme"),
            Some("Light theme"),
            Some("Dark theme"),
          ),
          buttons.map(Rendered.attribute(_, "title")) ==== buttons.map(Rendered.attribute(_, "aria-label")),
          buttons.map(Rendered.attribute(_, "type")) ==== List.fill(3)(Some("button")),
          buttons.map(Rendered.attribute(_, "aria-pressed")) ==== Theme
            .all
            .map(theme => Some((theme === model.theme).toString)),
          buttons.map(Rendered.click) ==== Theme.all.map(theme => Some(Msg.ThemeChosen(theme))),
        )
      )
    }

  def skipButton: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val first = Rendered.all(model).drop(1).headOption
      Result.all(
        List(
          first.map(_.name) ==== Some("button"),
          first.map(Rendered.textOf) ==== Some("Skip to the content"),
          first.flatMap(Rendered.click) ==== Some(Msg.SkippedToContent),
        )
      )
    }

  def externalLinks: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val external = Rendered.named(model, "a").filter(link => Rendered.attribute(link, "target").nonEmpty)
      Result.all(
        Result.assert(external.nonEmpty).log("The page has no link to another site") ::
          external.map { link =>
            Result.all(
              List(
                Rendered.attribute(link, "target") ==== Some("_blank"),
                Rendered.attribute(link, "rel") ==== Some("noopener noreferrer"),
                Result.assert(Rendered.attribute(link, "href").exists(_.startsWith("https://"))).log("address"),
                Result.assert(Rendered.textOf(link).endsWith("opens in a new tab)")).log(Rendered.textOf(link)),
              )
            )
          }
      )
    }

  def internalLinks: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val internal = Rendered.named(model, "a").filter(link => Rendered.attribute(link, "target").isEmpty)
      Result.all(
        internal.map { link =>
          val href = Rendered.attribute(link, "href").getOrElse("")
          Result.assert(Route.parse(href).nonEmpty && href.startsWith("#/")).log(s"[$href] is not a page of the site")
        }
      )
    }

  def images: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield Result.all(
      Rendered
        .named(model, "img")
        .map(image => Result.assert(Rendered.attribute(image, "alt").nonEmpty).log("an image has no alt"))
    )

  def addCompanyLink: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val links = Rendered.named(model, "a").filter(Rendered.hasClass(_, "gh"))
      Result.all(
        List(
          links.map(Rendered.attribute(_, "href")) ==== List(Some(Site.AddCompanyUrl)),
          links.map(Rendered.textOf) ==== List("Add a company on GitHub (a form for a new issue, opens in a new tab)"),
        )
      )
    }

  def footer: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val text  = Rendered.named(model, "footer").map(Rendered.textOf).mkString
      val links = Rendered.named(model, "footer").flatMap(Rendered.elements).filter(_.name === "a")
      Result.all(
        List(
          Result.assert(text.contains("Active: the evidence is from 2022 or later.")).log(text),
          Result.assert(text.contains("Old evidence: the newest evidence is older than 2022.")).log(text),
          links.map(Rendered.attribute(_, "href")).headOption ==== Some(Some(Site.RepositoryUrl)),
        )
      )
    }

  def badge: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val inHeader = Rendered.named(model, "header").flatMap(Rendered.elements)
      val badges   = inHeader.filter(Rendered.hasClass(_, "built-with"))
      val brand    = inHeader.indexWhere(Rendered.hasClass(_, "brand"))
      val position = inHeader.indexWhere(Rendered.hasClass(_, "built-with"))
      Result.all(
        List(
          badges.map(_.name) ==== List("button"),
          badges.map(Rendered.attribute(_, "type")) ==== List(Some("button")),
          badges.map(Rendered.textOf) ==== List(TechStack.Badge),
          badges.map(Rendered.click) ==== List(Some(Msg.BuiltWithChosen)),
          Result.assert(brand >= 0 && position > brand).log(s"brand at $brand, badge at $position"),
          Rendered.all(model).count(Rendered.hasClass(_, "built-with")) ==== 1,
        )
      )
    }

  def builtWith: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val inFooter = Rendered.named(model, "footer").flatMap(Rendered.elements)
      val sections =
        inFooter.filter(tag => tag.name === "section" && Rendered.attribute(tag, "id").contains(Ids.BuiltWith))
      val inside   = sections.flatMap(Rendered.elements)
      val titles   = inside.filter(_.name === "h2")
      val links    = inside.filter(_.name === "a")
      val tools    = TechStack.groups.flatMap(TechStack.tools)
      Result.all(
        List(
          sections.length ==== 1,
          sections.map(Rendered.attribute(_, "aria-labelledby")) ==== List(Some(Ids.BuiltWithTitle)),
          titles.map(Rendered.textOf) ==== List(TechStack.Heading),
          titles.map(Rendered.attribute(_, "id")) ==== List(Some(Ids.BuiltWithTitle)),
          titles.map(Rendered.attribute(_, "tabindex")) ==== List(Some("-1")),
          inside.filter(_.name === "h3").map(Rendered.textOf) ==== TechStack.groups.map(TechStack.label),
          links.map(Rendered.attribute(_, "href")) ==== tools.map(tool => Some(tool.url)),
          links.map(Rendered.textOf) ==== tools.map(tool => s"${tool.name} (the project site, opens in a new tab)"),
        )
      )
    }

  def loading: Result = {
    val model  = Model(Page.Known(Route.All), Arrival.FirstPage, DataState.Loading, Query.empty, Theme.Light)
    val status = Rendered.all(model).filter(tag => Rendered.attribute(tag, "role").contains("status"))
    Result.all(
      List(
        status.map(Rendered.textOf) ==== List("Loading the companies"),
        Rendered.named(model, "h1").map(Rendered.textOf) ==== List(Site.Title),
        // The footer has a list of the tech stack. The companies are in `main`.
        Rendered.named(model, "main").flatMap(Rendered.elements).count(_.name === "li") ==== 0,
      )
    )
  }

  def failed: Result = {
    val model  = Model(
      Page.Known(Route.All),
      Arrival.FirstPage,
      DataState.Failed(LoadError.HttpStatus(404)),
      Query.empty,
      Theme.Light
    )
    val alerts = Rendered.all(model).filter(tag => Rendered.attribute(tag, "role").contains("alert"))
    Result.all(
      List(
        alerts.length ==== 1,
        Result.assert(alerts.map(Rendered.textOf).mkString.contains("HTTP 404 for data/companies.json")).log("reason"),
        Rendered.named(model, "h1").map(Rendered.textOf) ==== List("The companies did not load"),
        Result
          .assert(
            alerts.flatMap(Rendered.elements).filter(_.name === "a").map(Rendered.attribute(_, "href")) === List(
              Some(Site.DataFileUrl)
            )
          )
          .log("link"),
      )
    )
  }
}
