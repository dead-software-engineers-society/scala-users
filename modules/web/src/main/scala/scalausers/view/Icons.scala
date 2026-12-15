package scalausers.view

import tyrian.*
import tyrian.Html.*
import tyrian.SVG.{d, path, viewBox}

/** Line icons from the Lucide set: 24 by 24 units, with a stroke of 1.5. They take the color of the text. */
object Icons {

  private def icon(size: Int, paths: List[String]): Html[Nothing] = iconWithClass("icon", size, paths)

  private def iconWithClass(className: String, size: Int, paths: List[String]): Html[Nothing] =
    svg(
      cls := className,
      viewBox := "0 0 24 24",
      attribute("width", size.toString),
      attribute("height", size.toString),
      attribute("fill", "none"),
      attribute("stroke", "currentColor"),
      attribute("stroke-width", "1.5"),
      attribute("stroke-linecap", "round"),
      attribute("stroke-linejoin", "round"),
      attribute("aria-hidden", "true"),
      attribute("focusable", "false"),
    )(paths.map(data => path(d := data)))

  def search(size: Int): Html[Nothing] = icon(size, List("M11 3a8 8 0 1 0 0 16 8 8 0 0 0 0-16Z", "m21 21-4.3-4.3"))

  def sun(size: Int): Html[Nothing] = icon(
    size,
    List(
      "M12 8a4 4 0 1 0 0 8 4 4 0 0 0 0-8Z",
      "M12 2v2M12 20v2M4.93 4.93l1.41 1.41M17.66 17.66l1.41 1.41M2 12h2M20 12h2M6.34 17.66l-1.41 1.41M19.07 4.93l-1.41 1.41",
    ),
  )

  def moon(size: Int): Html[Nothing] = icon(size, List("M12 3a6 6 0 0 0 9 9 9 9 0 1 1-9-9Z"))

  /** A screen: the theme of the system. */
  def monitor(size: Int): Html[Nothing] = icon(
    size,
    List("M4 3h16a2 2 0 0 1 2 2v10a2 2 0 0 1-2 2H4a2 2 0 0 1-2-2V5a2 2 0 0 1 2-2Z", "M8 21h8", "M12 17v4"),
  )

  /** An arrow that points up and to the right: the link opens another site. */
  def external(size: Int): Html[Nothing] = icon(size, List("M7 7h10v10", "M7 17 17 7"))

  /** A plus sign: add something. */
  def plus(size: Int): Html[Nothing] = icon(size, List("M5 12h14", "M12 5v14"))

  def chevron(size: Int): Html[Nothing] = icon(size, List("m9 18 6-6-6-6"))

  /** An arrow that points down: the button opens a menu. It has the class `chevron` too, so that the style sheet can
    * turn it when the menu is open.
    */
  def chevronDown(size: Int): Html[Nothing] = iconWithClass("icon chevron", size, List("m6 9 6 6 6-6"))

  /** The 3 stacked, slanted bars of the Scala logo, filled with the color of the text. The class is `className`. */
  def scalaLogo(className: String, size: Int): Html[Nothing] =
    svg(
      cls := className,
      viewBox := "0 0 16 16",
      attribute("width", size.toString),
      attribute("height", size.toString),
      attribute("fill", "currentColor"),
      attribute("aria-hidden", "true"),
      attribute("focusable", "false"),
    )(
      List(
        "M3 2.6c0-.5 10-1.8 10-2.6v3.4c0 .8-10 2.1-10 2.6Z",
        "M3 7.3c0-.5 10-1.8 10-2.6v3.4c0 .8-10 2.1-10 2.6Z",
        "M3 12c0-.5 10-1.8 10-2.6v3.4c0 .8-10 2.1-10 2.6Z",
      ).map(data => path(d := data))
    )
}
