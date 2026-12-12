package scalausers.gen

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import io.circe.Json
import scalausers.model.EvidenceType
import scalausers.site.Site

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

/** Checks of the issue form that the link "Add a company on GitHub" opens, `.github/ISSUE_TEMPLATE/add-company.yml`. */
object IssueFormSpec extends Properties {

  override def tests: List[Test] = List(
    example("the form that the site links exists and is valid YAML with a name and a description", form),
    example("the form asks for each fact of a company, and only the notes are optional", fields),
    example("the list of evidence types of the form has the same kinds as the data", evidenceTypes),
    example("the form adds the label add scala user to the new issue", labels),
  )

  /** The root folder of the repository: the first folder, from the working folder up, that has `.github`. */
  private def repositoryRoot: Either[String, Path] = {
    val start = Paths.get("").toAbsolutePath
    Iterator
      .iterate(Option(start))(_.flatMap(path => Option(path.getParent)))
      .takeWhile(_.nonEmpty)
      .flatten
      .find(path => Files.isDirectory(path.resolve(".github")))
      .toRight(s"No folder with .github from ${start.toString} up")
  }

  private lazy val loaded: Either[String, Json] =
    for {
      root <- repositoryRoot
      file = root.resolve(".github").resolve("ISSUE_TEMPLATE").resolve(Site.IssueFormFile)
      text <- Either
                .catchNonFatal(new String(Files.readAllBytes(file), StandardCharsets.UTF_8))
                .leftMap(error => s"Cannot read ${file.toString}: ${error.toString}")
      json <- io.circe
                .yaml
                .v12
                .parser
                .parse(text)
                .leftMap(error => s"${file.toString} is not valid YAML: ${error.getMessage}")
    } yield json

  private def withForm(check: Json => Result): Result = loaded.fold(error => Result.failure.log(error), check)

  private def body(json: Json): List[Json] = json.hcursor.downField("body").as[List[Json]].getOrElse(Nil)

  private def text(json: Json, path: String*): Option[String] =
    path.foldLeft(json.hcursor: io.circe.ACursor)(_.downField(_)).as[String].toOption

  def form: Result =
    withForm { json =>
      Result.all(
        List(
          text(json, "name") ==== Some("Add a company"),
          Result.assert(text(json, "description").exists(_.nonEmpty)).log("description"),
          Result.assert(text(json, "title").exists(_.startsWith("Add a company"))).log("title"),
          Result
            .assert(body(json).headOption.flatMap(text(_, "type")).contains("markdown"))
            .log("The form starts with the rules"),
        )
      )
    }

  def fields: Result =
    withForm { json =>
      val inputs   = body(json).filter(item => text(item, "type").exists(_ =!= "markdown"))
      val required =
        inputs.map(item => item.hcursor.downField("validations").downField("required").as[Boolean].getOrElse(false))
      Result.all(
        List(
          inputs.flatMap(text(_, "id")) ==== List(
            "name",
            "country",
            "city",
            "use",
            "evidence-url",
            "evidence-type",
            "evidence-date",
            "notes"
          ),
          required ==== List(true, true, true, true, true, true, true, false),
          Result
            .assert(inputs.forall(item => text(item, "attributes", "label").exists(_.nonEmpty)))
            .log("Each field has a label"),
        )
      )
    }

  def evidenceTypes: Result =
    withForm { json =>
      val options = body(json)
        .filter(item => text(item, "id").contains("evidence-type"))
        .flatMap(_.hcursor.downField("attributes").downField("options").as[List[String]].getOrElse(Nil))
      options ==== EvidenceType.all.map(EvidenceType.label)
    }

  def labels: Result =
    withForm { json =>
      json.hcursor.downField("labels").as[List[String]].toOption ==== Some(List("add scala user"))
    }
}
