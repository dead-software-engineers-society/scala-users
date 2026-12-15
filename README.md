# scala-users

A website that lists companies that are known to use Scala: https://scala-users.dses.io/

Each company has a public source that shows its Scala use: its engineering blog, its GitHub organization or repository, its careers page or a job ad on its job board, a conference talk, a vendor case study, or the official adopter list of ZIO or of Typelevel Cats.

The site is written in Scala 3. It is a static site on GitHub Pages.

## What the site shows

- The companies in 3 views: all companies on one page, in groups by continent, and in groups by country.
- Each company under the country of its headquarters and under each country where it has an office. The page of all companies shows each company one time, in its headquarters. The continents view shows it one time in each continent where it has a location.
- For each company in a location: the name, the city (if the data has one), the country, what it uses Scala for, the evidence link with its type and date, and the status. In an office, the card links the country of the headquarters. When the office has no Scala work of its own, the card shows the Scala work of the headquarters, or of the first office that has some, and the country of that work.
- A search box, a status filter and an evidence filter.
- A world map with one marker for each country, and an index of places with the number of companies of each continent and country. A company counts in each country where it has its headquarters or an office, and one time in each continent.
- 3 themes: light, dark and system. The system theme follows the setting of the system, also when it changes while the page is open. The first visit uses the system theme. The choice is kept in `localStorage`.
- A list of all companies in `<noscript>`, for a browser with no JavaScript.
- A page about how this website is built with Scala: the tech stack with what each tool does in the site, and how the parts of the site fit. The "This site is built with Scala 3" badge in the header and the line "This website is built with Scala 3." in the footer link to it. The texts name the site, so that nobody reads them as a fact about the companies. The page with no JavaScript has the same tech stack. The texts and the list are `TechStack` in `modules/core/src/main/scala/scalausers/site/TechStack.scala`. The list has no version numbers, so a library update does not make it wrong.

### Routes

Each view and each country has its own address, so a link opens it directly.

| Hash | Page |
| --- | --- |
| `#/` | All companies |
| `#/continents` | The companies in groups by continent |
| `#/continent/{continent}` | One continent, for example `#/continent/europe` or `#/continent/north-america` |
| `#/countries` | The companies in groups by country |
| `#/country/{code}` | One country, for example `#/country/au` |
| `#/built-with-scala` | How this website is built with Scala |

### Status

- `active`: the evidence is from 2022 or later.
- `old-evidence`: the newest evidence is older than 2022.
- Closed: the company does not exist any more. The data gives it with the company field `closed`, not with `status`, and the site shows it for each location of the company.

## Add or change a company

To ask for a new company without a change to the data, [open an issue with the form "Add a company"](https://github.com/dead-software-engineers-society/scala-users/issues/new?template=add-company.yml). The form is [`.github/ISSUE_TEMPLATE/add-company.yml`](.github/ISSUE_TEMPLATE/add-company.yml).

To ask for a new office of a company that the site lists already, [open an issue with the form "Add an office"](https://github.com/dead-software-engineers-society/scala-users/issues/new?template=add-office.yml), which is [`.github/ISSUE_TEMPLATE/add-office.yml`](.github/ISSUE_TEMPLATE/add-office.yml). Each form links the other.

On the site, the button "Add a company" in the header opens a menu with a link to each form: "A new company" opens the form "Add a company", and "An office of a listed company" opens the form "Add an office".

Both forms add the label `add scala user` to the new issue. Their lists of evidence types must have the same kinds as `EvidenceType`, and a test checks that.

To add or change a company yourself, change the data. All data is in one file: [`modules/core/src/main/resources/data/companies.yaml`](modules/core/src/main/resources/data/companies.yaml).

1. Add an entry to `companies`, in the order of the names. The headquarters has a country and a city. Each office has a country, and the city is optional. Keep the offices in the order of their country codes. The headquarters and each office can have the Scala work there: `use`, `evidence` and `status`, all 3 together. Leave out `offices` when the company has no office outside the country of its headquarters.

   ```yaml
     - name: "Example"
       headquarters:
         country: "au"
         city: "Sydney"
         use: "Payments backend with Cats Effect and http4s"
         evidence:
           url: "https://example.com/blog/why-we-use-scala"
           type: engineering-blog
           date: "2024-05"
         status: active
       offices:
         - country: "nz"
         - country: "sg"
           city: "Singapore"
           use: "Search services with ZIO"
           evidence:
             url: "https://example.com/jobs/123"
             type: job-ad
             date: "2026-11"
           status: active
   ```

   To add an office of a listed company, add it to `offices` of that company.

   With the Scala work, `team-city` names the city where the Scala team works, when it is not the city of the location. For a company that does not exist any more, add `closed` with the month (`yyyy-MM`) or the year (`yyyy`) when it stopped to exist.

2. If the country is not in `countries` yet, add it there with its ISO 3166-1 alpha-2 code in lower case, its name, its continent, and the latitude and longitude of a point in the country for the map marker. Keep the countries in the order of their codes.
3. Run `sbt test`. The tests decode and validate the file.

The rules that the build checks:

- The country code is an ISO 3166-1 alpha-2 code, and the country is in `countries`.
- The evidence URL uses `https`.
- `evidence.type` is one of `engineering-blog`, `open-source`, `job-ad`, `careers-page`, `talk`, `case-study` and `adopter-list`.
- `evidence.date` is a month (`yyyy-MM`) or a year (`yyyy`), and it is not in the future.
- `status` is `active` or `old-evidence`, and it agrees with the evidence date.
- A company is in `companies` one time only, and has each country one time only: in its headquarters or in one office.
- A location has `use`, `evidence` and `status` all together, or none of them. `team-city` is only with them, and is not the city of the location. Each company has Scala work in at least one location.
- `closed` is not in the future.
- Each country of `countries` has the headquarters or an office of at least one company.
- The `use` text has 100 characters at most, starts with a capital letter and has no full stop at the end.

The build does not open the evidence links. Check that the page loads and that it shows the Scala use before you add it.

## Architecture

```
modules/
├── core   Scala 3 for the JVM and for Scala.js: the model, the circe codecs, the rules of the data,
│          the routes, the search, the listings of each page and the geometry of the world map.
│          The data file is src/main/resources/data/companies.yaml.
├── gen    JVM: reads and validates the data file, and writes the generated files of the site.
│          It renders index.html with the HTML tags of Tyrian (tyrian-tags).
└── web    Scala.js: the Tyrian app (cats-effect). The update logic has no side effects, and the
           views are functions from the model to HTML.
```

Vite can load its configuration only as JavaScript, so `vite.config.js` is the only JavaScript file in the repository. `static/styles/main.css` has the styles.

### Data pipeline

```
modules/core/src/main/resources/data/companies.yaml   the data (tracked)
        │  sbt gen/run        decodes and validates it, then writes:
        ├─▶ index.html                                 the page, with the <noscript> list (not tracked)
        ├─▶ main.js                                    the entry of the web app for Vite (not tracked)
        ├─▶ static/public/data/companies.json          the data that the web app loads (not tracked)
        └─▶ static/public/flags/*.svg                  the flag of each country, from the npm package flag-icons (not tracked)
        │  vite build         links the Scala.js app (fullLinkJS) and bundles the site
        ▼
dist/  →  sbt publishToGitHubPages  →  the gh-pages branch
```

`sbt gen/run` fails, and writes nothing, when the data file is not valid or when `flag-icons` has no flag for a country.

## Prerequisites

- JDK 21 and sbt (the build uses sbt 2)
- Node.js 26 (LTS). The build also works with Node.js 24.

`.sbtopts` has `--server`, so `sbt` starts with no thin client in this repository. The Vite plugin for Scala.js reads the last line of the output of sbt, and the sbt 2 client prints a terminal control code there. To use the client for your own commands, run `sbt --client`.

## Local development

```bash
npm install     # one time. It also installs flag-icons, which sbt gen/run needs
npm run dev     # sbt gen/run, then the Vite server
```

Open http://localhost:5173/

```bash
sbt gen/run                       # writes index.html, main.js, the data and the flags again
sbt test                          # core on the JVM and on Scala.js, gen (with the checks of the data file) and web
sbt scalafmtCheckAll              # format check. sbt scalafmtAll fixes the format
sbt "scalafixAll --check"         # lint check. sbt scalafixAll fixes what it can
npm run build && npm run preview  # the production build in dist/, and a server for it
```

If `sbt test` fails with `Referring to non-existent class` or `Referring to non-existent method` for a class of this project, for example `scalausers.data.CatalogCodecs$`, the incremental compiler left old Scala.js files in `target`, for example after a file moved to another package. Run `sbt coreJS/clean` (or `sbt clean`), then `sbt test` again. See [Linking Errors](https://www.scala-js.org/doc/project/linking-errors.html) in the Scala.js documentation.

## Deployment

`.github/workflows/deploy.yml` builds the site and publishes `dist/` to the `gh-pages` branch with [sbt-github-pages](https://github.com/kevin-lee/sbt-github-pages):

- on each push to `main`, and
- on a manual run (Actions, Deploy, Run workflow).

`.github/workflows/ci.yml` checks the format, the lint rules, the tests and the build for each pull request and each push to `main`.

Repository settings: Settings, Pages, Deploy from a branch, `gh-pages` and `/ (root)`.

### Google Analytics

The site uses Google Analytics 4 (GA4) when the repository has the Actions secret `GA_TRACKING_ID`, as the docs projects of sbt-docusaur do. The value is one GA4 Measurement ID, for example `G-ABC123`, or more IDs separated by commas. `deploy.yml` gives it to `sbt gen/run`, which adds the Google tag to `index.html`. With no secret, and in a local build, `index.html` has no Google tag. A value that is not a Measurement ID stops the build.

The routes are in the hash, for example `#/company/zalando`, and the default page view of GA4 drops the hash. So the Google tag has `send_page_view: false`, and the web app sends each page view itself, with the full address and the title of the page. In the GA4 data stream, turn off Enhanced measurement, Page views, "Page changes based on browser history events". Else GA4 counts each move to another page 2 times.

To try it locally: `GA_TRACKING_ID=G-ABC123 sbt gen/run`.

### Custom domain

The custom domain is in [`static/public/CNAME`](static/public/CNAME). Vite copies it to `dist/CNAME`, so each deploy has it. The Vite `base` is `./`, so the site also works at the `github.io` project path.
