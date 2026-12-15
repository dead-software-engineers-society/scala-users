package scalausers.view

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import refined4s.types.all.*
import scalausers.app.{AddMenu, Model, Msg, Page}
import scalausers.model.Status
import scalausers.router.Route
import scalausers.site.{Site, TechStack, Theme}
import tyrian.*
import tyrian.Html.*

/** The shell of each page: the header, the content and the footer. */
object Layout {

  /** The 3 views in the header, and the pages that belong to each one. */
  private enum View derives Eq {
    case AllCompanies
    case Continents
    case Countries
  }

  private def viewOf(page: Page): Option[View] = page match {
    case Page.Known(Route.All) => View.AllCompanies.some
    case Page.Known(Route.Continents | Route.ContinentOf(_)) => View.Continents.some
    case Page.Known(Route.Countries | Route.CountryOf(_)) => View.Countries.some
    // A company page belongs to no view: the company has a country in more than one of them.
    case Page.Known(Route.CompanyOf(_) | Route.BuiltWithScala) | Page.NotFound(_) => none[View]
  }

  private def viewLink(page: Page)(view: View): Html[Msg] = {
    val (name, route) = view match {
      case View.AllCompanies => ("All companies", Route.All)
      case View.Continents => ("Continents", Route.Continents)
      case View.Countries => ("Countries", Route.Countries)
    }
    // `page` for the page itself, and `true` for a page inside the view, for example one country.
    val current       =
      if (page === Page.Known(route)) List(attribute("aria-current", "page"))
      else if (viewOf(page).exists(_ === view)) List(attribute("aria-current", "true"))
      else Nil
    a(List(href := Route.render(route)) ++ current)(text(name))
  }

  def themeLabel(theme: Theme): String = theme match {
    case Theme.Light => "Light theme"
    case Theme.Dark => "Dark theme"
    case Theme.System => "System theme"
  }

  private def themeIcon(theme: Theme): Html[Nothing] = theme match {
    case Theme.Light => Icons.sun(18)
    case Theme.Dark => Icons.moon(18)
    case Theme.System => Icons.monitor(18)
  }

  /** One button for each theme. `aria-pressed` tells a screen reader which theme is in use. */
  private def themeButtons(current: Theme): Html[Msg] =
    div(cls := "theme-switch", attribute("role", "group"), attribute("aria-label", "Theme"))(
      Theme
        .all
        .map(theme =>
          button(
            tpe := "button",
            cls := "theme-btn",
            attribute("aria-label", themeLabel(theme)),
            title := themeLabel(theme),
            attribute("aria-pressed", (theme === current).toString),
            onClick(Msg.ThemeChosen(theme)),
          )(themeIcon(theme))
        )
    )

  /** A link of the menu of "Add a company" to an issue form. A click closes the menu, and the browser opens the form in
    * a new tab, so the click handler must not stop the default action.
    */
  private def addOption(address: Uri, name: String, note: String): Html[Msg] =
    li(
      Ui.externalLinkWith(
        "add-option",
        address,
        List(
          Icons.external(14),
          span(cls := "add-text")(
            strong(text(name)),
            Ui.hidden(". "),
            span(cls := "add-note")(text(note)),
          ),
        ),
        "a form for a new issue on GitHub",
        List(onClick(Msg.AddMenuClosed).noPreventDefault),
      )
    )

  /** The button "Add a company" and its menu, with a link to each issue form: a new company, or an office of a company
    * that the site lists already. The menu is a list of links, and the button says with `aria-expanded` whether it
    * shows.
    */
  private def addCompany(menu: AddMenu): Html[Msg] = {
    val open = menu === AddMenu.Open
    div(cls := "add", id := Ids.AddCompany)(
      button(
        tpe := "button",
        cls := "gh",
        id := Ids.AddCompanyButton,
        attribute("aria-expanded", open.toString),
        attribute("aria-controls", Ids.AddCompanyMenu),
        onClick(Msg.AddMenuToggled),
      )(Icons.plus(16), text("Add a company"), Icons.chevronDown(16)),
      ul(List(cls := "add-menu", id := Ids.AddCompanyMenu) ++ Option.unless(open)(attribute("hidden", "")).toList)(
        addOption(Site.AddCompanyUrl, "A new company", "The site does not list it yet"),
        addOption(
          Site.AddOfficeUrl,
          "An office of a listed company",
          "A country where a company on the site has an office"
        ),
      ),
    )
  }

  private def header(model: Model): Html[Msg] =
    tag("header")(cls := "top")(
      div(cls := "wrap")(
        a(cls := "brand", href := Route.render(Route.All))(
          img(src := "logo.png", alt := "", attribute("width", "32"), attribute("height", "32")),
          span(text(Site.Title)),
        ),
        a(
          List(cls := "built-with", href := Route.render(Route.BuiltWithScala)) ++
            Ui.current(model.page === Page.Known(Route.BuiltWithScala))
        )(
          span(cls := "built-with-mark", attribute("aria-hidden", "true"))(),
          // A narrow screen shows only the logo, and the text is for a screen reader only (see `main.css`).
          Icons.scalaLogo("built-with-logo", 16),
          span(cls := "built-with-text")(text(TechStack.Badge)),
        ),
        nav(cls := "views", attribute("aria-label", "Views"))(
          List(View.AllCompanies, View.Continents, View.Countries).map(viewLink(model.page))
        ),
        div(cls := "top-right")(
          // An outlined button with a plus sign and a down arrow (see `main.css`).
          addCompany(model.addMenu),
          themeButtons(model.theme),
        ),
      )
    )

  /** The line that says that the site itself is built with Scala, with a link to the page about it. */
  private val builtWith: Html[Msg] =
    p(cls := "made")(
      span(cls := "built-with-mark", attribute("aria-hidden", "true"))(),
      strong(text(TechStack.FooterLine)),
      text(s" ${TechStack.FooterDetail} "),
      a(cls := "made-link", href := Route.render(Route.BuiltWithScala))(text(TechStack.MoreLink)),
    )

  private val footer: Html[Msg] =
    tag("footer")(cls := "foot")(
      div(cls := "wrap")(
        p(
          text(
            s"${Status.label(Status.Active)}: the evidence is from ${Status.FirstActiveYear.toString} or later. " +
              s"${Status.label(Status.OldEvidence)}: the newest evidence is older than ${Status.FirstActiveYear.toString}. " +
              s"${Status.label(Status.Closed)}: the company does not exist any more. " +
              "The map has one marker for each country, and a larger marker means more companies."
          )
        ),
        p(
          Ui.externalLink("foot-link", Site.RepositoryUrl, List(text(s"${Site.Title} on GitHub")), "the repository"),
          text("."),
        ),
        builtWith,
      )
    )

  def page(model: Model): Html[Msg] =
    div(id := Ids.App)(
      button(tpe := "button", cls := "skip", onClick(Msg.SkippedToContent))(text("Skip to the content")),
      header(model),
      tag("main")(id := Ids.Main)(div(cls := "wrap")(PageView.content(model))),
      footer,
    )
}
