package scalausers.gen

import cats.data.NonEmptyList
import cats.syntax.all.*
import extras.render.syntax.*
import hedgehog.*
import hedgehog.runner.*

import scala.compiletime.testing.{typeCheckErrors, typeChecks}

object AnalyticsSpec extends Properties {

  override def tests: List[Test] = List(
    example("the setting is the environment variable GA_TRACKING_ID, as in the docs projects", settingName),
    property("no setting, an empty setting or only commas and spaces give no analytics", noAnalytics),
    property("the setting has one ID, or more IDs separated by commas, with spaces around them", validIds),
    property("an ID that is not a GA4 Measurement ID fails, and the error names each such ID", invalidIds),
    property("MeasurementId.from accepts G- and then upper-case letters and digits only", measurementIdFrom),
    example("MeasurementId(literal) compiles only when the ID is valid", measurementIdLiteral),
    example("the gtag library is loaded with the first ID", loaderSrc),
    example("the config script configures each ID with no automatic page view", configScript),
    example("the error for IDs that are not valid names the setting and each ID", invalidIdsMessage),
  )

  private val genIdBody: Gen[String] =
    Gen.string(Gen.frequency1(3 -> Gen.upper, 2 -> Gen.digit), Range.linear(1, 12))

  private val genId: Gen[String] = genIdBody.map("G-" + _)

  private val genSpaces: Gen[String] = Gen.string(Gen.constant(' '), Range.linear(0, 2))

  private def idsOf(ids: List[String]): List[Analytics.MeasurementId] =
    ids.map(Analytics.MeasurementId.unsafeFrom)

  def settingName: Result = Analytics.SettingName ==== "GA_TRACKING_ID"

  def noAnalytics: Property =
    for {
      setting <- Gen
                   .choice1(
                     Gen.constant(none[String]),
                     Gen.string(Gen.element1(' ', ','), Range.linear(0, 5)).map(_.some),
                   )
                   .log("setting")
    } yield Analytics.fromSetting(setting) ==== none[Analytics].asRight[GenError]

  def validIds: Property =
    for {
      ids    <- genId.list(Range.linear(1, 4)).log("ids")
      spaces <- genSpaces.log("spaces")
    } yield {
      val setting  = ids.map(id => spaces + id + spaces).mkString(",")
      val expected = NonEmptyList.fromList(idsOf(ids)).map(Analytics.apply)
      Result.all(
        List(
          Result.assert(expected.isDefined).log("the generator must give at least one ID"),
          Analytics.fromSetting(setting.some) ==== expected.asRight[GenError],
        )
      )
    }

  def invalidIds: Property =
    for {
      valid   <- genId.list(Range.linear(0, 3)).log("valid")
      invalid <- Gen
                   .choice1(
                     genIdBody,
                     genIdBody.map("UA-" + _),
                     genIdBody.map(body => "g-" + body),
                     genIdBody.map(body => "G-" + body.toLowerCase + "-"),
                     genIdBody.map(body => "G-" + body + "\""),
                   )
                   .list(Range.linear(1, 3))
                   .log("invalid")
    } yield Analytics.fromSetting((valid ++ invalid).mkString(",").some) ====
      GenError.InvalidMeasurementIds(invalid).asLeft[Option[Analytics]]

  def measurementIdFrom: Property =
    for {
      text <- Gen
                .choice1(genId, Gen.string(Gen.ascii, Range.linear(0, 10)), genIdBody.map("G-" + _ + " "))
                .log("text")
    } yield {
      val expected = text.length > 2 && text.startsWith("G-") && text.drop(2).forall(c => c.isDigit || c.isUpper)
      Analytics.MeasurementId.from(text).isRight ==== expected
    }

  def measurementIdLiteral: Result =
    Result.all(
      List(
        Result.assert(typeChecks("""Analytics.MeasurementId("G-ABC123")""")).log("G-ABC123 must compile"),
        Result.assert(!typeChecks("""Analytics.MeasurementId("UA-123")""")).log("UA-123 must not compile"),
        Result.assert(!typeChecks("""Analytics.MeasurementId("G-")""")).log("G- must not compile"),
        Result.assert(!typeChecks("""Analytics.MeasurementId("G-abc")""")).log("G-abc must not compile"),
        Result
          .assert(
            typeCheckErrors("""Analytics.MeasurementId("UA-123")""")
              .exists(_.message.contains("G- and then upper-case letters and digits"))
          )
          .log(typeCheckErrors("""Analytics.MeasurementId("UA-123")""").map(_.message).mkString("\n")),
        Result
          .assert(
            typeCheckErrors("""val id = "G-1"; Analytics.MeasurementId(id)""")
              .exists(_.message.contains("use Analytics.MeasurementId.from"))
          )
          .log(typeCheckErrors("""val id = "G-1"; Analytics.MeasurementId(id)""").map(_.message).mkString("\n")),
      )
    )

  private val twoIds: Analytics =
    Analytics(NonEmptyList.of(Analytics.MeasurementId("G-ABC123"), Analytics.MeasurementId("G-XYZ789")))

  def loaderSrc: Result =
    Result.all(
      List(
        twoIds.loaderSrc ==== "https://www.googletagmanager.com/gtag/js?id=G-ABC123",
        twoIds.ids.head.render ==== "G-ABC123",
      )
    )

  def configScript: Result =
    twoIds.configScript ==== List(
      "window.dataLayer = window.dataLayer || [];",
      "function gtag() { dataLayer.push(arguments); }",
      """gtag("js", new Date());""",
      """gtag("config", "G-ABC123", { send_page_view: false });""",
      """gtag("config", "G-XYZ789", { send_page_view: false });""",
    ).mkString("\n")

  def invalidIdsMessage: Result =
    GenError.message(GenError.InvalidMeasurementIds(List("UA-123", "G-abc"))) ====
      "GA_TRACKING_ID has IDs that are not GA4 Measurement IDs (G- and then upper-case letters and digits): " +
      "UA-123, G-abc. Remove GA_TRACKING_ID to build the site with no analytics."
}
