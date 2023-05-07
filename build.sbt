
ThisBuild / scalaVersion     := "2.13.10"
ThisBuild / version          := "0.1.0-SNAPSHOT"
ThisBuild / organization     := "dses"
ThisBuild / organizationName := "Dead Software Engineers Society"

lazy val scalaUsers = (project in file("."))
  .enablePlugins(DocusaurPlugin)
  .settings(
    name := "scala-users",
    /* Docs { */
    docusaurDir := (ThisBuild / baseDirectory).value / "website",
    docusaurBuildDir := docusaurDir.value / "build",
    /* } Docs */
  )

