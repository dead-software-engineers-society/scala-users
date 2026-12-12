package scalausers.html

/** Text for HTML that is written as a string. The JVM renderer of Tyrian does not escape text or attribute
  * values, and it writes an end tag for each element, so `gen` uses these 2 functions.
  */
object HtmlText {

  /** Escapes the 5 characters that have a meaning in HTML text and in attribute values. */
  def escape(text: String): String =
    text.flatMap {
      case '&' => "&amp;"
      case '<' => "&lt;"
      case '>' => "&gt;"
      case '"' => "&quot;"
      case '\'' => "&#39;"
      case other => other.toString
    }

  private val VoidEndTags: List[String] = List("meta", "link", "img", "br", "hr", "input").map(name => s"</$name>")

  /** Removes the end tags of void elements (for example `</meta>`), which are not valid HTML.
    * Use it only on HTML whose text is escaped, so that the text cannot have such a tag.
    */
  def withoutVoidEndTags(html: String): String =
    VoidEndTags.foldLeft(html)((result, endTag) => result.replace(endTag, ""))
}
