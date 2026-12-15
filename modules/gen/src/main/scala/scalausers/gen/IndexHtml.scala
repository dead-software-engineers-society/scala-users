package scalausers.gen

import cats.syntax.all.*
import extras.render.syntax.*
import scalausers.directory.{ContinentCount, CountryCount, Directory, Listing, Query}
import scalausers.html.HtmlText
import scalausers.model.*
import scalausers.router.Route
import scalausers.site.{Site, TechStack, Theme, ToolGroup}
import tyrian.*
import tyrian.Html.*

/** Renders `index.html` with the HTML tags of Tyrian.
  *
  * The JVM renderer of Tyrian does not escape text or attribute values, so each value from the data goes
  * through [[HtmlText.escape]]. It also writes an end tag for void elements, which [[HtmlText.withoutVoidEndTags]]
  * removes. Vite changes the addresses that start with `/` to the base of the site.
  */
object IndexHtml {

  val PageTitle: String = s"${Site.Title} - companies that use Scala"

  /** Social media needs an absolute address for the image. The file is `static/public/social-card.jpg`. */
  val SocialCardUrl: String = Site.Url.value + "social-card.jpg"

  /** Sets the theme before the first paint, so that the page does not flash in the other theme: the stored
    * choice of the visitor, or else [[Theme.default]]. For `system`, the styles follow the setting of the system.
    * The web app reads the attribute when it starts.
    */
  val ThemeScript: String =
    List(
      """(function () {""",
      s"""  var themes = [${Theme.all.map(theme => "\"" + Theme.slug(theme) + "\"").mkString(", ")}];""",
      """  var theme = null;""",
      s"""  try { theme = window.localStorage.getItem("${Site.ThemeStorageKey}"); } catch (e) { theme = null; }""",
      s"""  if (themes.indexOf(theme) < 0) { theme = "${Theme.slug(Theme.default)}"; }""",
      s"""  document.documentElement.setAttribute("${Site.ThemeAttribute}", theme);""",
      """})();""",
    ).mkString("\n")

  /** With no JavaScript, the root of the app would show "Loading" and never change, so it is hidden.
    * `!important` is necessary: Vite puts the style sheet of the site after this style, and the style
    * sheet sets `display` for the root of the app.
    */
  val NoScriptStyle: String = "#app{display:none !important}"

  private def escaped(value: String): Elem[Nothing] = text(HtmlText.escape(value))

  private def metaName(key: String, value: String): Html[Nothing] =
    meta(name := key, content := HtmlText.escape(value))

  private def metaProperty(key: String, value: String): Html[Nothing] =
    meta(attribute("property", key), content := HtmlText.escape(value))

  private def countryName(catalog: Catalog, code: Country.Code): String =
    catalog.country(code).fold(code.render)(_.name.render)

  /** A company in one of its locations, as on its card: the place, the country of the headquarters for an office,
    * the Scala work with the country of the work when it is in another country or the city of the team when it is in
    * another city, and the status that the card shows.
    */
  private def company(catalog: Catalog)(entry: CompanyLocation): Html[Nothing] = {
    val location     = entry.location
    val place        = (location.city.map(_.render).toList :+ countryName(catalog, location.country)).mkString(", ")
    val headquarters =
      if (location.isHeadquarters) ""
      else s" Headquarters: ${countryName(catalog, entry.company.headquarters.country)}."
    val work         = entry.work.toList.flatMap {
      case (code, found) =>
        val team     = found.city.fold("")(city => s"${city.render}, ")
        val from     =
          if (code =!= location.country) s"Scala work in $team${countryName(catalog, code)}: "
          else found.city.fold("")(city => s"Scala team in ${city.render}: ")
        val evidence = s"${EvidenceType.label(found.evidence.kind)}, ${EvidenceDate.label(found.evidence.date)}"
        List(
          escaped(s" $from${found.use.render}. Evidence: "),
          a(href := HtmlText.escape(found.evidence.url.render), rel := "noopener")(escaped(evidence)),
          escaped(s". Status: ${Status.label(entry.status.getOrElse(found.status))}."),
        )
    }
    li(List(strong(escaped(entry.company.name.render)), escaped(s", $place.$headquarters")) ++ work)
  }

  private def countrySection(catalog: Catalog)(place: CountryCount): List[Html[Nothing]] = {
    val companies = Directory.listing(catalog, Route.CountryOf(place.country.code), Query.empty) match {
      case Listing.Flat(found) => found
      case Listing.Grouped(groups) => groups.flatMap(_.companies)
    }
    List(h3(escaped(place.country.name.render)), ul(companies.map(company(catalog))))
  }

  private def continentSection(catalog: Catalog)(place: ContinentCount): Html[Nothing] =
    section(h2(escaped(Continent.name(place.continent))) :: place.countries.flatMap(countrySection(catalog)))

  /** One group of the tech stack: its name, then a link for each tool, with a comma between the links. */
  private def stackGroup(group: ToolGroup): Html[Nothing] = {
    val links     = TechStack
      .tools(group)
      .map(tool => a(href := HtmlText.escape(tool.url.value), rel := "noopener")(escaped(tool.name.render)))
    val separated = links.flatMap(link => List(escaped(", "), link)).drop(1)
    p(strong(escaped(TechStack.label(group))) :: escaped(": ") :: separated)
  }

  /** The tech stack of the site, as in the footer of the web app. */
  private val stackSection: Html[Nothing] =
    section(cls := "no-js-stack")(h2(escaped(TechStack.Heading)) :: TechStack.groups.map(stackGroup))

  /** The list of all companies for a browser with no JavaScript, by continent and country. */
  private def noscriptList(catalog: Catalog, description: String): Html[Nothing] =
    noscript(
      div(cls := "no-js")(
        List(
          h1(escaped(Site.Title)),
          p(escaped(description)),
          p(escaped("The search, the filters and the map need JavaScript. This is the list of all companies.")),
        ) ++ Directory.places(catalog).map(continentSection(catalog)) :+ stackSection
      )
    )

  /** What shows until the web app starts. */
  private val boot: Html[Nothing] =
    div(id := "app")(
      div(cls := "boot")(
        p(cls := "boot-title")(escaped(Site.Title)),
        p(escaped("Loading the companies")),
      )
    )

  /** The Google tag: the library, loaded with `async`, and the script that configures each ID. The config is before
    * the script of the app, so that `gtag` exists when the app sends the first page view.
    */
  private def googleTag(analytics: Analytics): List[Html[Nothing]] =
    List(
      script(attribute("async", ""), src := HtmlText.escape(analytics.loaderSrc))(),
      raw("script")(analytics.configScript),
    )

  private def page(catalog: Catalog, analytics: Option[Analytics]): Html[Nothing] = {
    val description = Site.description(catalog.companies.length, catalog.countries.length)
    html(lang := "en")(
      head(
        List(
          meta(charset := "utf-8"),
          metaName("viewport", "width=device-width, initial-scale=1"),
          title(escaped(PageTitle)),
          metaName("description", description),
          metaName("color-scheme", "light dark"),
          link(rel := "canonical", href := Site.Url.value),
          link(rel := "icon", tpe := "image/png", href := "/favicon.png"),
          metaProperty("og:title", PageTitle),
          metaProperty("og:description", description),
          metaProperty("og:url", Site.Url.value),
          metaProperty("og:type", "website"),
          metaProperty("og:site_name", Site.Title),
          metaProperty("og:image", SocialCardUrl),
          metaName("twitter:card", "summary_large_image"),
          metaName("twitter:title", PageTitle),
          metaName("twitter:description", description),
          metaName("twitter:image", SocialCardUrl),
          raw("script")(ThemeScript),
        ) ++ analytics.toList.flatMap(googleTag) ++ List(
          link(rel := "stylesheet", href := "/static/styles/main.css"),
          noscript(raw("style")(NoScriptStyle)),
        )
      ),
      body(
        boot,
        noscriptList(catalog, description),
        script(tpe := "module", src := "/main.js")(),
      ),
    )
  }

  /** The page, with the Google tag when `analytics` has IDs. */
  def render(catalog: Catalog, analytics: Option[Analytics]): String =
    "<!DOCTYPE html>" + HtmlText.withoutVoidEndTags(page(catalog, analytics).render)
}
