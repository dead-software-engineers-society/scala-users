package scalausers.gen

import cats.data.NonEmptyList
import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.all.*
import scalausers.Gens
import scalausers.directory.Directory
import scalausers.html.HtmlText
import scalausers.model.*
import scalausers.site.{Site, TechStack}

object IndexHtmlSpec extends Properties {

  override def tests: List[Test] = List(
    property("the page is a full HTML document that starts with the doctype", document),
    property("the head has the title, the description with the counts, the icon, the styles and the social tags", head),
    property("the page has the root of the app, the script of the app and the theme script", app),
    property("no void element has an end tag", voidElements),
    property("the noscript list has each company in each of its locations with all its facts", noscriptList),
    example(
      "an office in the noscript list has the headquarters, and the country of the work from another country",
      noscriptOffice
    ),
    property(
      "the noscript list has a heading for each continent and each country, in the order of the index of places",
      noscriptHeadings
    ),
    property("the noscript page ends with the Built with Scala section, with a link for each tool", noscriptStack),
    example("text and addresses from the data are escaped", escaped),
    example("the theme script sets the stored theme, or else the theme of the system", themeScript),
    property("with no analytics, the page has no Google tag", noAnalytics),
    property("with analytics, the head loads the Google tag and runs its config before the app", withAnalytics),
  )

  private def count(text: String, part: String): Int = text.sliding(part.length).count(_ === part)

  private def noscriptOf(html: String): String = {
    val start = html.lastIndexOf("<noscript>")
    html.substring(start, html.indexOf("</noscript>", start))
  }

  def document: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val html = IndexHtml.render(catalog, none[Analytics])
      Result.all(
        List(
          Result.assert(html.startsWith("<!DOCTYPE html><html lang=\"en\">")).log(html.take(60)),
          Result.assert(html.endsWith("</body></html>")).log(html.takeRight(40)),
          count(html, "<html") ==== 1,
          count(html, "<head>") ==== 1,
          count(html, "<body>") ==== 1,
        )
      )
    }

  def head: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val html        = IndexHtml.render(catalog, none[Analytics])
      val description = HtmlText.escape(Site.description(catalog.companies.length, catalog.countries.length))
      Result.all(
        List(
          """<meta charset="utf-8">""",
          """<meta name="viewport" content="width=device-width, initial-scale=1">""",
          "<title>Scala Users - companies that use Scala</title>",
          s"""<meta name="description" content="$description">""",
          """<link rel="canonical" href="https://scala-users.dses.io/">""",
          """<link rel="icon" type="image/png" href="/favicon.png">""",
          """<link rel="stylesheet" href="/static/styles/main.css">""",
          """<meta property="og:title" content="Scala Users - companies that use Scala">""",
          s"""<meta property="og:description" content="$description">""",
          """<meta property="og:url" content="https://scala-users.dses.io/">""",
          """<meta property="og:type" content="website">""",
          """<meta property="og:image" content="https://scala-users.dses.io/social-card.jpg">""",
          """<meta name="twitter:card" content="summary_large_image">""",
          """<meta name="color-scheme" content="light dark">""",
        ).map(part => Result.assert(html.contains(part)).log(s"missing: $part"))
      )
    }

  def app: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val html = IndexHtml.render(catalog, none[Analytics])
      Result.all(
        List(
          Result.assert(html.contains("""<div id="app">""")).log("app root"),
          Result.assert(html.contains("""<script type="module" src="/main.js"></script>""")).log("app script"),
          Result.assert(html.contains(s"<script>${IndexHtml.ThemeScript}</script>")).log("theme script"),
          Result
            .assert(html.indexOf(IndexHtml.ThemeScript) < html.indexOf("</head>"))
            .log("the theme script is in the head"),
          Result
            .assert(html.contains("<noscript><style>#app{display:none !important}</style></noscript>"))
            .log("the app root is hidden with no JavaScript"),
        )
      )
    }

  def voidElements: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val html = IndexHtml.render(catalog, none[Analytics])
      Result.all(List("</meta>", "</link>", "</img>", "</br>").map(tag => Result.assert(!html.contains(tag)).log(tag)))
    }

  private def name(catalog: Catalog, code: Country.Code): String =
    catalog.country(code).map(_.name.value.value).getOrElse("")

  /** The item of the noscript list for a company in one of its locations. */
  private def item(catalog: Catalog, entry: CompanyLocation): String = {
    val location     = entry.location
    val place        = (location.city.map(_.value.value).toList :+ name(catalog, location.country)).mkString(", ")
    val headquarters =
      if (location.isHeadquarters) "" else s" Headquarters: ${name(catalog, entry.company.headquarters.country)}."
    val work         = entry.work.fold("") {
      case (code, found) =>
        val team     = found.city.fold("")(city => s"${city.value.value}, ")
        val from     =
          if (code =!= location.country) s"Scala work in $team${name(catalog, code)}: "
          else found.city.fold("")(city => s"Scala team in ${city.value.value}: ")
        val evidence = s"${EvidenceType.label(found.evidence.kind)}, ${EvidenceDate.label(found.evidence.date)}"
        s" $from${found.use.value.value}. " +
          s"""Evidence: <a href="${found.evidence.url.value.value}" rel="noopener">$evidence</a>. """ +
          s"Status: ${Status.label(entry.status.getOrElse(found.status))}."
    }
    s"<li><strong>${entry.company.name.value.value}</strong>, $place.$headquarters$work</li>"
  }

  def noscriptList: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val list = noscriptOf(IndexHtml.render(catalog, none[Analytics]))
      Result.all(
        (count(list, "<li>") ==== Directory.entries(catalog).length) ::
          Directory.entries(catalog).map { entry =>
            val expected = item(catalog, entry)
            Result.assert(list.contains(expected)).log(s"missing: $expected")
          }
      )
    }

  def noscriptOffice: Result = {
    def country(code: String, name: String): Country =
      Country(
        Country.Code.unsafeFrom(code),
        Country.Name.unsafeFrom(NonBlankString.unsafeFrom(name)),
        Continent.Oceania,
        GeoPoint(GeoPoint.Latitude(-25.0), GeoPoint.Longitude(134.0)),
      )
    val work                                         = ScalaWork(
      Company.ScalaUse(NonBlankString("Payments backend")),
      Evidence(
        HttpsUrl.unsafeFrom(Uri("https://example.com/a")),
        EvidenceType.Talk,
        EvidenceDate.OfYear(EvidenceDate.Year(2024)),
      ),
      Status.Active,
      none[Company.City],
    )
    val company                                      = Company(
      Company.Name(NonBlankString("Scala Shop")),
      Company.Slug("scala-shop"),
      Location.Headquarters(Country.Code("au"), Company.City(NonBlankString("Sydney")), work.some),
      List(Location.Office(Country.Code("nz"), none[Company.City], none[ScalaWork])),
      none[EvidenceDate],
    )
    Catalog.from(List(country("au", "Australia"), country("nz", "New Zealand")), List(company)) match {
      case Right(catalog) =>
        val list = noscriptOf(IndexHtml.render(catalog, none[Analytics]))
        Result.all(
          List(
            "<li><strong>Scala Shop</strong>, Sydney, Australia. Payments backend. " +
              """Evidence: <a href="https://example.com/a" rel="noopener">Talk, 2024</a>. Status: Active.</li>""",
            "<li><strong>Scala Shop</strong>, New Zealand. Headquarters: Australia. Scala work in Australia: " +
              """Payments backend. Evidence: <a href="https://example.com/a" rel="noopener">Talk, 2024</a>. """ +
              "Status: Active.</li>",
          ).map(expected => Result.assert(list.contains(expected)).log(s"missing: $expected"))
        )
      case Left(errors) => Result.failure.log(errors.toList.mkString(", "))
    }
  }

  def noscriptHeadings: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val list     = noscriptOf(IndexHtml.render(catalog, none[Analytics]))
      val places   = Directory.places(catalog)
      val expected = places.flatMap { place =>
        s"<h2>${Continent.name(place.continent)}</h2>" :: place
          .countries
          .map(c => s"<h3>${c.country.name.value.value}</h3>")
      } :+ s"<h2>${TechStack.Heading}</h2>"
      val found    = "<h[23]>[^<]*</h[23]>".r.findAllIn(list).toList
      Result.all(
        List(
          found ==== expected,
          Result.assert(list.contains("<h1>Scala Users</h1>")).log("h1"),
        )
      )
    }

  def noscriptStack: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val list    = noscriptOf(IndexHtml.render(catalog, none[Analytics]))
      val section = list.substring(math.max(list.indexOf("<section class=\"no-js-stack\">"), 0))
      val groups  = TechStack.groups.map { group =>
        val links = TechStack
          .tools(group)
          .map(tool => s"""<a href="${tool.url.value}" rel="noopener">${tool.name.toValue}</a>""")
          .mkString(", ")
        s"<p><strong>${TechStack.label(group)}</strong>: $links</p>"
      }
      Result.all(
        List(
          Result.assert(list.contains("<section class=\"no-js-stack\">")).log("section"),
          Result
            .assert(section.startsWith(s"<section class=\"no-js-stack\"><h2>${TechStack.Heading}</h2>"))
            .log(section),
          Result.assert(section.endsWith("</section></div>")).log("the section is the end of the noscript page"),
        ) ++ groups.map(group => Result.assert(section.contains(group)).log(s"missing: $group"))
      )
    }

  def escaped: Result = {
    val au      = Country.Code("au")
    val country = Country(
      au,
      Country.Name(NonBlankString("Aus<tralia>")),
      Continent.Oceania,
      GeoPoint(GeoPoint.Latitude(-25.0), GeoPoint.Longitude(134.0)),
    )
    val company = Company(
      Company.Name(NonBlankString("""Fish & <Chips> "Ltd"""")),
      Company.Slug("fish-chips-ltd"),
      Location.Headquarters(
        au,
        Company.City(NonBlankString("Syd'ney")),
        ScalaWork(
          Company.ScalaUse(NonBlankString("<script>alert(1)</script>")),
          Evidence(
            HttpsUrl.unsafeFrom(Uri("https://example.com/a?b=1&c='2'")),
            EvidenceType.EngineeringBlog,
            EvidenceDate.OfYearMonth(EvidenceDate.Year(2024), EvidenceDate.Month(Month(5))),
          ),
          Status.Active,
          none[Company.City],
        ).some,
      ),
      Nil,
      none[EvidenceDate],
    )
    Catalog.from(List(country), List(company)) match {
      case Right(catalog) =>
        val html = IndexHtml.render(catalog, none[Analytics])
        Result.all(
          List(
            Result.assert(html.contains("<strong>Fish &amp; &lt;Chips&gt; &quot;Ltd&quot;</strong>")).log("name"),
            Result.assert(html.contains("Syd&#39;ney")).log("city"),
            Result.assert(html.contains("<h3>Aus&lt;tralia&gt;</h3>")).log("country"),
            Result.assert(html.contains("&lt;script&gt;alert(1)&lt;/script&gt;")).log("use"),
            Result
              .assert(html.contains("""href="https://example.com/a?b=1&amp;c=&#39;2&#39;""""))
              .log("address"),
            Result.assert(!html.contains("<script>alert(1)</script>")).log("a script from the data is in the page"),
            Result.assert(!html.contains("<Chips>")).log("a tag from the data is in the page"),
          )
        )
      case Left(errors) => Result.failure.log(errors.toList.mkString(", "))
    }
  }

  def themeScript: Result =
    Result.all(
      List(
        Result
          .assert(IndexHtml.ThemeScript.contains(s"""localStorage.getItem("${Site.ThemeStorageKey}")"""))
          .log("storage key"),
        Result
          .assert(IndexHtml.ThemeScript.contains("""var themes = ["system", "light", "dark"];"""))
          .log("the stored values that the script accepts"),
        Result
          .assert(IndexHtml.ThemeScript.contains("""if (themes.indexOf(theme) < 0) { theme = "system"; }"""))
          .log("the theme with no stored value or with a value that is not known"),
        // The styles follow the setting of the system for `data-theme="system"`, so the script does not read it.
        Result.assert(!IndexHtml.ThemeScript.contains("prefers-color-scheme")).log("system setting"),
        Result.assert(IndexHtml.ThemeScript.contains(s"""setAttribute("${Site.ThemeAttribute}"""")).log("attribute"),
        Result.assert(!IndexHtml.ThemeScript.contains("</")).log("the script must not close the script element"),
      )
    )

  def noAnalytics: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val html = IndexHtml.render(catalog, none[Analytics])
      Result.all(
        List("googletagmanager", "gtag(", "dataLayer").map(part => Result.assert(!html.contains(part)).log(part))
      )
    }

  def withAnalytics: Property =
    for {
      catalog <- Gens.genCatalog.log("catalog")
    } yield {
      val analytics =
        Analytics(NonEmptyList.of(Analytics.MeasurementId("G-ABC123"), Analytics.MeasurementId("G-XYZ789")))
      val html      = IndexHtml.render(catalog, analytics.some)
      val loader    = """<script async="" src="https://www.googletagmanager.com/gtag/js?id=G-ABC123"></script>"""
      val config    = s"<script>${analytics.configScript}</script>"
      Result.all(
        List(
          Result.assert(html.contains(loader)).log(s"missing: $loader"),
          Result.assert(html.contains(config)).log(s"missing: $config"),
          count(html, "googletagmanager.com/gtag/js") ==== 1,
          Result.assert(html.indexOf(config) < html.indexOf("</head>")).log("the config is in the head"),
          Result.assert(html.indexOf(loader) < html.indexOf(config)).log("the loader is before the config"),
          Result
            .assert(html.indexOf(config) < html.indexOf("/main.js"))
            .log("the config runs before the app, so that gtag exists for the first page view"),
        )
      )
    }
}
