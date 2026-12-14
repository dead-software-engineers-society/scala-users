package scalausers.view

import extras.render.syntax.*
import scalausers.app.Msg
import scalausers.site.{TechStack, Tool}
import tyrian.*
import tyrian.Html.*

/** The page `#/built-with-scala`: how this website is built with Scala. It needs no company data, so it shows also
  * while the data loads and when the data did not load.
  */
object BuiltWithView {

  private def card(name: String, tools: List[Tool], spoken: String): Html[Msg] =
    div(cls := "stack-card")(
      h3(text(name)),
      dl(
        tools.flatMap(tool =>
          List(
            dt(Ui.externalLink("stack-link", tool.url, List(text(tool.name.render)), spoken)),
            dd(text(tool.purpose.render)),
          )
        )
      ),
    )

  private val intro: Html[Msg] =
    section(cls := "head about")(
      p(cls := "eyebrow")(
        span(cls := "built-with-mark", attribute("aria-hidden", "true"))(),
        text(TechStack.Eyebrow),
      ),
      PageView.pageTitle(List(text(TechStack.Heading))),
      p(cls := "lede")(text(TechStack.Intro)),
      p(cls := "about-note")(text(TechStack.Note)),
    )

  private val stack: Html[Msg] =
    section(cls := "about-sec")(
      h2(cls := "sec")(text(TechStack.StackHeading)),
      div(cls := "stack-cards")(
        TechStack.groups.map(group => card(TechStack.label(group), TechStack.tools(group), "the project site")) :+
          card("Source", List(TechStack.Source), "the repository")
      ),
    )

  private val parts: Html[Msg] =
    section(cls := "about-sec")(
      h2(cls := "sec")(text(TechStack.PartsHeading)),
      ol(cls := "flow")(
        TechStack.parts.map(part => li(strong(text(part.name.render)), p(text(part.does.render))))
      ),
    )

  val page: List[Html[Msg]] = List(intro, stack, parts)
}
