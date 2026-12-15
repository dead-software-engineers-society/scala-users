package scalausers.gen

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import io.circe.Json
import scalausers.model.EvidenceType
import scalausers.site.Site

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

/** Checks of the issue forms: `.github/ISSUE_TEMPLATE/add-company.yml`, for a new company, and
  * `.github/ISSUE_TEMPLATE/add-office.yml`, for an office of a company that the site lists already. The menu of the
  * button "Add a company" in the header of the site links each one.
  */
object IssueFormSpec extends Properties {

  override def tests: List[Test] = List(
    example("the forms exist and are valid YAML with a name and a description", form),
    example("the company form asks for the headquarters, the Scala work and the other offices", companyFields),
    example(
      "the office form asks for the company, the country and a link, and the Scala work is optional",
      officeFields
    ),
    example("the lists of evidence types of the forms have the same kinds as the data", evidenceTypes),
    example("the forms add the label add scala user to the new issue", labels),
    example("each form links the other form", links),
    example(
      "the company form asks for the address of the company page, and the office form accepts it for the company",
      companyPageAddress
    ),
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

  private def load(fileName: String): Either[String, Json] =
    for {
      root <- repositoryRoot
      file = root.resolve(".github").resolve("ISSUE_TEMPLATE").resolve(fileName)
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

  private lazy val companyForm: Either[String, Json] = load(Site.IssueFormFile)
  private lazy val officeForm: Either[String, Json]  = load(Site.OfficeFormFile)

  private def withForms(check: (Json, Json) => Result): Result =
    (companyForm, officeForm).tupled.fold(error => Result.failure.log(error), check.tupled)

  private def body(json: Json): List[Json] = json.hcursor.downField("body").as[List[Json]].getOrElse(Nil)

  private def text(json: Json, path: String*): Option[String] =
    path.foldLeft(json.hcursor: io.circe.ACursor)(_.downField(_)).as[String].toOption

  /** The id of each field that is not text, and if it is required. */
  private def inputs(json: Json): List[(String, Boolean)] =
    body(json)
      .filter(item => text(item, "type").exists(_ =!= "markdown"))
      .map(item =>
        text(item, "id").getOrElse("") ->
          item.hcursor.downField("validations").downField("required").as[Boolean].getOrElse(false)
      )

  private def labelled(json: Json): Result =
    Result
      .assert(
        body(json)
          .filter(item => text(item, "type").exists(_ =!= "markdown"))
          .forall(item => text(item, "attributes", "label").exists(_.nonEmpty))
      )
      .log("Each field has a label")

  def form: Result =
    withForms { (company, office) =>
      Result.all(
        List(company -> "Add a company", office -> "Add an office").flatMap {
          case (json, name) =>
            List(
              text(json, "name") ==== Some(name),
              Result.assert(text(json, "description").exists(_.nonEmpty)).log(s"$name: description"),
              Result.assert(text(json, "title").exists(_.startsWith(name))).log(s"$name: title"),
              Result
                .assert(body(json).headOption.flatMap(text(_, "type")).contains("markdown"))
                .log(s"$name: the form starts with the rules"),
            )
        }
      )
    }

  def companyFields: Result =
    withForms { (company, _) =>
      Result.all(
        List(
          inputs(company) ==== List(
            "name"                 -> true,
            "slug"                 -> false,
            "headquarters-country" -> true,
            "headquarters-city"    -> true,
            "country"              -> true,
            "city"                 -> true,
            "use"                  -> true,
            "evidence-url"         -> true,
            "evidence-type"        -> true,
            "evidence-date"        -> true,
            "offices"              -> false,
            "notes"                -> false,
          ),
          labelled(company),
        )
      )
    }

  def officeFields: Result =
    withForms { (_, office) =>
      Result.all(
        List(
          inputs(office) ==== List(
            "name"          -> true,
            "country"       -> true,
            "city"          -> false,
            "office-url"    -> true,
            "use"           -> false,
            "evidence-url"  -> false,
            "evidence-type" -> false,
            "evidence-date" -> false,
            "notes"         -> false,
          ),
          labelled(office),
        )
      )
    }

  def evidenceTypes: Result =
    withForms { (company, office) =>
      Result.all(List(company, office).map { json =>
        val options = body(json)
          .filter(item => text(item, "id").contains("evidence-type"))
          .flatMap(_.hcursor.downField("attributes").downField("options").as[List[String]].getOrElse(Nil))
        options ==== EvidenceType.all.map(EvidenceType.label)
      })
    }

  def labels: Result =
    withForms { (company, office) =>
      Result.all(
        List(company, office).map(json =>
          json.hcursor.downField("labels").as[List[String]].toOption ==== Some(List("add scala user"))
        )
      )
    }

  /** The text of the rules at the start of the form. */
  private def rules(json: Json): String =
    body(json).headOption.flatMap(text(_, "attributes", "value")).getOrElse("")

  def links: Result =
    withForms { (company, office) =>
      Result.all(
        List(
          Result
            .assert(rules(company).contains(s"(${Site.AddOfficeUrl.value})"))
            .log("The company form links the office form"),
          Result
            .assert(rules(office).contains(s"(${Site.AddCompanyUrl.value})"))
            .log("The office form links the company form"),
        )
      )
    }

  private def description(json: Json, id: String): String =
    body(json).find(item => text(item, "id").contains(id)).flatMap(text(_, "attributes", "description")).getOrElse("")

  def companyPageAddress: Result =
    withForms { (company, office) =>
      Result.all(
        List(
          Result
            .assert(description(company, "slug").contains("#/company/"))
            .log(s"The slug field of the company form: ${description(company, "slug")}"),
          Result
            .assert(description(office, "name").contains("#/company/"))
            .log(s"The name field of the office form: ${description(office, "name")}"),
        )
      )
    }
}
