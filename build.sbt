import ProjectInfo.*

ThisBuild / scalaVersion := props.ProjectScalaVersion
ThisBuild / version := "0.1.0-SNAPSHOT"
ThisBuild / organization := "dses"
ThisBuild / organizationName := "Dead Software Engineers Society"
ThisBuild / scalacOptions ++= List("-deprecation", "-feature", "-unchecked", "-Wunused:all", "-Wvalue-discard")
/* The `derives Eq` of Kittens expands inline code that has a `@nowarn`. With `-Wunused:all`, Scala 3.10 reports that
 * `@nowarn` as unused, with no position in the source, once for each `derives` clause. This option hides only that message.
 */
ThisBuild / scalacOptions += "-Wconf:msg=@nowarn annotation does not suppress any warnings:s"

lazy val hedgehogSettings = List(
  libraryDependencies ++= libs.tests.hedgehogLibs,
)

/* The model, the data decoders, the routes and the pure logic of the pages, for the JVM and for Scala.js.
 * The data file is `modules/core/src/main/resources/data/companies.yaml`.
 */
lazy val core = crossProject(JSPlatform, JVMPlatform)
  .withoutSuffixFor(JVMPlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/core"))
  .settings(
    name := "core",
    libraryDependencies ++= List(
      libs.catsCore,
      libs.kittens,
      libs.circeCore,
      libs.circeParser,
      libs.circeGeneric,
      libs.refined4sCore,
      libs.refined4sCirce,
      libs.refined4sCats,
      libs.refined4sExtrasRender,
      libs.extrasRender,
      libs.extrasCats,
    ),
    hedgehogSettings,
  )

/* The Tyrian app. Vite bundles it (see `vite.config.js`). */
lazy val web = project
  .in(file("modules/web"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(core.js % "compile->compile;test->test")
  .settings(
    name := "web",
    scalaJSUseMainModuleInitializer := true,
    Compile / mainClass := Some("scalausers.Main"),
    // The tests run in Node.js with no page, so they do not start the app.
    Test / scalaJSUseMainModuleInitializer := false,
    scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.ESModule) },
    libraryDependencies ++= List(
      libs.tyrianIo,
      libs.catsEffect,
      libs.scalaJsDom,
    ),
    hedgehogSettings,
  )

/* Reads and validates the data file on the JVM, and writes `index.html`, `main.js`, the data for the
 * web app and the flags of the countries (see `GenerateSite`).
 */
lazy val gen = project
  .in(file("modules/gen"))
  .dependsOn(core.jvm % "compile->compile;test->test")
  .settings(
    name := "gen",
    libraryDependencies ++= List(
      libs.tyrianTags,
      libs.circeYaml,
    ),
    Compile / mainClass := Some("scalausers.gen.GenerateSite"),
    // `gen/run` runs in its own JVM, in the root folder of the repository, so the paths that it writes are relative to the root.
    Compile / run / fork := true,
    Compile / run / baseDirectory := (ThisBuild / baseDirectory).value,
    hedgehogSettings,
  )

lazy val root = project
  .in(file("."))
  .enablePlugins(GitHubPagesPlugin)
  .aggregate(core.jvm, core.js, web, gen)
  .settings(
    name := props.RepoName,
    gitHubPagesOrgName := props.GitHubUsername,
    gitHubPagesRepoName := props.RepoName,
    gitHubPagesSiteDir := baseDirectory.value / "dist",
  )
