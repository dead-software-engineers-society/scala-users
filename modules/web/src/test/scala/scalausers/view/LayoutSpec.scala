package scalausers.view

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import scalausers.WebGens
import scalausers.app.{AddMenu, Arrival, DataState, LoadError, Model, Msg, Page}
import scalausers.directory.Query
import scalausers.model.{Company, Continent}
import scalausers.router.Route
import scalausers.site.{Site, TechStack, Theme}
import tyrian.Tag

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
    property("the footer explains the 3 statuses and links the repository", footer),
    property(
      "the header has the badge after the name of the site, as a link to the page about how the site is built",
      badge
    ),
    property(
      "the badge has the Scala logo for a narrow screen, hidden from a screen reader, and its text in its own element",
      badgeLogo
    ),
    property("the footer says that this website is built with Scala 3, and links the page about it", builtWith),
    property(
      "the header has the button \"Add a company\", which says whether its menu is open and opens or closes it",
      addCompanyButton
    ),
    property(
      "the button \"Add a company\" has a plus icon before its text and a down arrow after it, hidden from a screen reader",
      addCompanyIcons
    ),
    property(
      "the menu of \"Add a company\" shows only when it is open, and has a link to each issue form, which closes the menu and opens the form",
      addCompanyMenu
    ),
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
        current(Page.Known(Route.BuiltWithScala)) ==== List(None, None, None),
        current(Page.Known(Route.CompanyOf(Company.Slug("alpha")))) ==== List(None, None, None),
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

  /** The element with the class `gh`: the button "Add a company" in the header. */
  private def addCompanyButtons(model: Model): List[Tag[Msg]] =
    Rendered.named(model, "header").flatMap(Rendered.elements).filter(Rendered.hasClass(_, "gh"))

  private def byId(model: Model, value: String): List[Tag[Msg]] =
    Rendered.all(model).filter(Rendered.attribute(_, "id") === Some(value))

  def addCompanyButton: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val buttons = addCompanyButtons(model)
      Result.all(
        List(
          buttons.map(_.name) ==== List("button"),
          buttons.map(Rendered.attribute(_, "type")) ==== List(Some("button")),
          buttons.map(Rendered.attribute(_, "id")) ==== List(Some(Ids.AddCompanyButton)),
          buttons.map(Rendered.textOf) ==== List("Add a company"),
          buttons.map(Rendered.attribute(_, "aria-expanded")) ==== List(
            Some((model.addMenu === AddMenu.Open).toString)
          ),
          buttons.map(Rendered.attribute(_, "aria-controls")) ==== List(Some(Ids.AddCompanyMenu)),
          buttons.map(Rendered.click) ==== List(Some(Msg.AddMenuToggled)),
        )
      )
    }

  def addCompanyIcons: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val buttons = addCompanyButtons(model)
      val icons   = buttons.flatMap(Rendered.elements).filter(_.name === "svg")
      val page    = Rendered.html(model)
      val start   = page.indexOf(s"id=\"${Ids.AddCompanyButton}\"")
      val html    = if (start < 0) "" else page.substring(start, page.indexOf("</button>", start))
      Result.all(
        List(
          icons.map(Rendered.attribute(_, "aria-hidden")) ==== List(Some("true"), Some("true")),
          icons.map(Rendered.textOf) ==== List("", ""),
          // The style sheet turns the down arrow when the menu is open.
          icons.map(Rendered.attribute(_, "class")) ==== List(Some("icon"), Some("icon chevron")),
          icons.map(Rendered.elements(_).filter(_.name === "path").map(Rendered.attribute(_, "d"))) ==== List(
            List(Some("M5 12h14"), Some("M12 5v14")),
            List(Some("m6 9 6 6 6-6")),
          ),
          Result
            .assert(
              html.indexOf("M5 12h14") >= 0 &&
                html.indexOf("M5 12h14") < html.indexOf("Add a company") &&
                html.indexOf("Add a company") < html.indexOf("m6 9 6 6 6-6")
            )
            .log(html),
        )
      )
    }

  def addCompanyMenu: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val groups = byId(model, Ids.AddCompany)
      val inside = groups.flatMap(Rendered.elements)
      val menus  = byId(model, Ids.AddCompanyMenu)
      val links  = menus.flatMap(Rendered.elements).filter(_.name === "a")
      val hidden = Option.when(model.addMenu === AddMenu.Closed)("")
      Result.all(
        List(
          groups.map(_.name) ==== List("div"),
          menus.map(_.name) ==== List("ul"),
          Result
            .assert(inside.exists(Rendered.hasClass(_, "gh")) && inside.exists(Rendered.hasClass(_, "add-menu")))
            .log("the group has the button and the menu"),
          menus.map(Rendered.attribute(_, "hidden")) ==== List(hidden),
          links.map(Rendered.attribute(_, "href")) ==== List(
            Some(Site.AddCompanyUrl.value),
            Some(Site.AddOfficeUrl.value),
          ),
          links.map(Rendered.textOf) ==== List(
            "A new company. The site does not list it yet (a form for a new issue on GitHub, opens in a new tab)",
            "An office of a listed company. A country where a company on the site has an office " +
              "(a form for a new issue on GitHub, opens in a new tab)",
          ),
          links.map(Rendered.attribute(_, "target")) ==== List(Some("_blank"), Some("_blank")),
          links.map(Rendered.click) ==== List(Some(Msg.AddMenuClosed), Some(Msg.AddMenuClosed)),
          // The click must not stop the browser from opening the form in a new tab.
          links.map(Rendered.preventsDefault(_, "click")) ==== List(Some(false), Some(false)),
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
          Result.assert(text.contains("Closed: the company does not exist any more.")).log(text),
          links.map(Rendered.attribute(_, "href")).headOption ==== Some(Some(Site.RepositoryUrl.value)),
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
      val current  = Option.when(model.page === Page.Known(Route.BuiltWithScala))("page")
      Result.all(
        List(
          badges.map(_.name) ==== List("a"),
          badges.map(Rendered.attribute(_, "href")) ==== List(Some("#/built-with-scala")),
          badges.map(Rendered.textOf) ==== List(TechStack.Badge),
          badges.map(Rendered.attribute(_, "aria-current")) ==== List(current),
          Result.assert(brand >= 0 && position > brand).log(s"brand at $brand, badge at $position"),
          Rendered.all(model).count(Rendered.hasClass(_, "built-with")) ==== 1,
        )
      )
    }

  /** On a screen of 640px or less, the CSS shows only the logo of the badge, and the text is for a screen reader only. */
  def badgeLogo: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val inBadge = Rendered.all(model).filter(Rendered.hasClass(_, "built-with")).flatMap(Rendered.elements).drop(1)
      val logos   = inBadge.filter(Rendered.hasClass(_, "built-with-logo"))
      val texts   = inBadge.filter(Rendered.hasClass(_, "built-with-text"))
      Result.all(
        List(
          logos.map(_.name) ==== List("svg"),
          logos.map(Rendered.attribute(_, "aria-hidden")) ==== List(Some("true")),
          logos.map(Rendered.attribute(_, "focusable")) ==== List(Some("false")),
          logos.map(Rendered.textOf) ==== List(""),
          logos.map(Rendered.elements(_).count(_.name === "path")) ==== List(3),
          texts.map(_.name) ==== List("span"),
          texts.map(Rendered.textOf) ==== List(TechStack.Badge),
        )
      )
    }

  def builtWith: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield {
      val lines = Rendered.named(model, "footer").flatMap(Rendered.elements).filter(Rendered.hasClass(_, "made"))
      val links = lines.flatMap(Rendered.elements).filter(_.name === "a")
      Result.all(
        List(
          lines.map(_.name) ==== List("p"),
          lines.map(Rendered.textOf) ==== List(
            s"${TechStack.FooterLine} ${TechStack.FooterDetail} ${TechStack.MoreLink}"
          ),
          lines.flatMap(Rendered.elements).filter(_.name === "strong").map(Rendered.textOf) ==== List(
            TechStack.FooterLine
          ),
          links.map(Rendered.attribute(_, "href")) ==== List(Some("#/built-with-scala")),
          links.map(Rendered.attribute(_, "target")) ==== List(None),
        )
      )
    }

  def loading: Result = {
    val model  =
      Model(Page.Known(Route.All), Arrival.FirstPage, DataState.Loading, Query.empty, Theme.Light, AddMenu.Closed)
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
      Theme.Light,
      AddMenu.Closed,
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
              Some(Site.DataFileUrl.value)
            )
          )
          .log("link"),
      )
    )
  }
}
