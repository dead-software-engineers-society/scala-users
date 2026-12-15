import sbt.*
import devoops.DevOopsGitHubPlugin.autoImport.findRepoOrgAndName

object ProjectInfo {

  object props {

    private val gitHubRepo = findRepoOrgAndName

    val GitHubUsername: String = gitHubRepo.fold("dead-software-engineers-society")(_.orgToString)
    val RepoName: String       = gitHubRepo.fold("scala-users")(_.nameToString)

    val ProjectScalaVersion = "3.10.1"

    val CatsVersion = "2.13.0"

    val CatsEffectVersion = "3.7.1"

    val KittensVersion = "3.5.0"

    val CirceVersion = "0.14.17"

    /* 0.16.1 is the newest release (June 2025). Maven Central also has 1.15.0, which is older (November 2023). */
    val CirceYamlVersion = "0.16.1"

    val Refined4sVersion = "1.21.0"

    val ExtrasVersion = "0.57.0"

    val TyrianVersion = "0.30.0-M6"

    val ScalaJsDomVersion = "2.8.1"

    val HedgehogVersion = "0.15.1"

  }

  /* sbt 2 has no `%%%`. `%%` adds the suffix of the platform (JVM or Scala.js) of the project. */
  object libs {

    lazy val catsCore   = "org.typelevel" %% "cats-core"   % props.CatsVersion
    lazy val catsEffect = "org.typelevel" %% "cats-effect" % props.CatsEffectVersion

    /* Derives the type class instances of Cats, for example `derives Eq`. */
    lazy val kittens = "org.typelevel" %% "kittens" % props.KittensVersion

    lazy val circeCore    = "io.circe" %% "circe-core"    % props.CirceVersion
    lazy val circeParser  = "io.circe" %% "circe-parser"  % props.CirceVersion
    lazy val circeGeneric = "io.circe" %% "circe-generic" % props.CirceVersion

    /* JVM only: `gen` reads the YAML data file with it. `v12` is the parser for YAML 1.2, in which the
     * country code of Norway, `no`, is a string and not the boolean `false`.
     */
    lazy val circeYaml = "io.circe" %% "circe-yaml-v12" % props.CirceYamlVersion

    lazy val refined4sCore  = "io.kevinlee" %% "refined4s-core"  % props.Refined4sVersion
    lazy val refined4sCirce = "io.kevinlee" %% "refined4s-circe" % props.Refined4sVersion
    lazy val refined4sCats  = "io.kevinlee" %% "refined4s-cats"  % props.Refined4sVersion

    lazy val refined4sExtrasRender = "io.kevinlee" %% "refined4s-extras-render" % props.Refined4sVersion

    lazy val extrasRender = "io.kevinlee" %% "extras-render" % props.ExtrasVersion
    lazy val extrasCats   = "io.kevinlee" %% "extras-cats"   % props.ExtrasVersion

    /* The Tyrian app (Scala.js). */
    lazy val tyrianIo = "io.indigoengine" %% "tyrian-io" % props.TyrianVersion

    /* The HTML tags of Tyrian. On the JVM, `gen` renders `index.html` with them.
     * The JVM artifact `tyrian` has no HTML tags in 0.30.0-M6: it is the runtime for terminal apps.
     */
    lazy val tyrianTags = "io.indigoengine" %% "tyrian-tags" % props.TyrianVersion

    lazy val scalaJsDom = "org.scala-js" %% "scalajs-dom" % props.ScalaJsDomVersion

    object tests {

      lazy val hedgehogLibs: List[ModuleID] = List(
        "qa.hedgehog" %% "hedgehog-core"   % props.HedgehogVersion % Test,
        "qa.hedgehog" %% "hedgehog-runner" % props.HedgehogVersion % Test,
        "qa.hedgehog" %% "hedgehog-sbt"    % props.HedgehogVersion % Test,
      )
    }
  }
}
