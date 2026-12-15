package scalausers

import cats.effect.IO
import org.scalajs.dom
import scalausers.app.{Effect, Model, Msg, Page, Update}
import scalausers.service.{Browser, CatalogRepository}
import scalausers.site.Theme
import scalausers.view.Layout
import tyrian.*
import tyrian.classic.*

object Main extends TyrianIOApp[Msg, Model] {

  def main(args: Array[String]): Unit = launch("app")

  /** A link of the site changes the page. A link to another site with no `target` opens in this tab. */
  def router: Location => Msg =
    Routing.basic(
      internalHref => Msg.RouteChanged(Page.fromHref(internalHref)),
      externalHref => Msg.FollowExternal(externalHref),
    )

  def init(flags: Map[String, String]): (Model, Cmd[IO, Msg]) =
    (
      Model.initial(Page.fromHref(dom.window.location.hash), Theme.default),
      Cmd.Batch[IO, Msg](
        Cmd.Run(Browser.currentTheme)(Msg.ThemeLoaded.apply),
        Cmd.Run(CatalogRepository.load)(Msg.DataLoaded.apply),
      ),
    )

  private def command(effect: Effect): Cmd[IO, Msg] = effect match {
    case Effect.OpenExternal(href) => Cmd.SideEffect(Browser.open(href))
    case Effect.StoreTheme(theme) => Cmd.SideEffect(Browser.storeTheme(theme))
    case Effect.ShowTheme(theme) => Cmd.SideEffect(Browser.showTheme(theme))
    case Effect.SetTitle(title) => Cmd.SideEffect(Browser.setTitle(title))
    case Effect.FocusHeading => Cmd.SideEffect(Browser.focusHeading)
    case Effect.TrackPageView(title) => Cmd.SideEffect(Browser.trackPageView(title))
  }

  def update(model: Model): Msg => (Model, Cmd[IO, Msg]) = { msg =>
    val (updated, effects) = Update.next(model, msg)
    (updated, Cmd.Batch[IO, Msg](effects.map(command)))
  }

  def view(model: Model): Html[Msg] = Layout.page(model)

  def subscriptions(model: Model): Sub[IO, Msg] = Sub.None
}
