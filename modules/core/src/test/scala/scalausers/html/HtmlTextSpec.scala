package scalausers.html

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object HtmlTextSpec extends Properties {

  override def tests: List[Test] = List(
    example("escape replaces the 5 characters that have a meaning in HTML", escapeExamples),
    property("an escaped text has no <, >, \" or ', and each & starts an entity", escapedIsSafe),
    property("a text with none of the 5 characters does not change", plainText),
    property("unescape(escape(text)) gives the text back", roundTrip),
    example("withoutVoidEndTags removes the end tags of void elements only", voidEndTags),
  )

  private def unescape(text: String): String =
    text
      .replace("&lt;", "<")
      .replace("&gt;", ">")
      .replace("&quot;", "\"")
      .replace("&#39;", "'")
      .replace("&amp;", "&")

  def escapeExamples: Result =
    Result.all(
      List(
        HtmlText.escape("AT&T") ==== "AT&amp;T",
        HtmlText.escape("<script>alert(1)</script>") ==== "&lt;script&gt;alert(1)&lt;/script&gt;",
        HtmlText.escape("""a "quote" and 'one'""") ==== "a &quot;quote&quot; and &#39;one&#39;",
        HtmlText.escape("&amp;") ==== "&amp;amp;",
        HtmlText.escape("São Paulo") ==== "São Paulo",
        HtmlText.escape("") ==== "",
      )
    )

  def escapedIsSafe: Property =
    for {
      text <-
        Gen
          .string(Gen.frequency1(4 -> Gen.unicode, 1 -> Gen.element1('&', '<', '>', '"', '\'')), Range.linear(0, 40))
          .log("text")
    } yield {
      val escaped = HtmlText.escape(text)
      Result.all(
        List(
          Result.assert(!escaped.exists(c => c === '<' || c === '>' || c === '"' || c === '\'')).log(escaped),
          Result.assert(escaped.replaceAll("&(amp|lt|gt|quot|#39);", "").indexOf('&') === -1).log(escaped),
        )
      )
    }

  def plainText: Property =
    for {
      text <- Gen.string(Gen.alphaNum, Range.linear(0, 40)).log("text")
    } yield HtmlText.escape(text) ==== text

  def roundTrip: Property =
    for {
      text <-
        Gen
          .string(Gen.frequency1(4 -> Gen.unicode, 1 -> Gen.element1('&', '<', '>', '"', '\'')), Range.linear(0, 40))
          .log("text")
    } yield unescape(HtmlText.escape(text)) ==== text

  def voidEndTags: Result =
    Result.all(
      List(
        HtmlText.withoutVoidEndTags(
          """<meta charset="utf-8"></meta><title>T</title>"""
        ) ==== """<meta charset="utf-8"><title>T</title>""",
        HtmlText.withoutVoidEndTags(
          """<link rel="icon" href="a.png"></link><img src="a.svg" alt=""></img><br></br><hr></hr><input type="search"></input>"""
        ) ====
          """<link rel="icon" href="a.png"><img src="a.svg" alt=""><br><hr><input type="search">""",
        HtmlText.withoutVoidEndTags(
          "<p>text</p><a href=\"#/\">x</a><div></div>"
        ) ==== "<p>text</p><a href=\"#/\">x</a><div></div>",
        HtmlText.withoutVoidEndTags("") ==== "",
      )
    )
}
