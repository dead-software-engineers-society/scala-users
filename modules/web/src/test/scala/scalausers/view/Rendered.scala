package scalausers.view

import cats.syntax.all.*
import org.scalajs.dom
import scala.scalajs.js
import scalausers.app.{Model, Msg}
import tyrian.{render, Attribute, Elem, Event, NamedAttribute, Property, Tag}

/** Helpers that read a view in the tests: as HTML text, and as a tree of elements. */
object Rendered {

  def html(model: Model): String = Layout.page(model).render

  def count(text: String, part: String): Int = text.sliding(part.length).count(_ === part)

  /** Each element of the tree, with the element itself first. */
  def elements(elem: Elem[Msg]): List[Tag[Msg]] = elem match {
    case tag @ Tag(_, _, children, _) => tag :: children.flatMap(elements)
    case _ => Nil
  }

  def all(model: Model): List[Tag[Msg]] = elements(Layout.page(model))

  def named(model: Model, name: String): List[Tag[Msg]] = all(model).filter(_.name === name)

  def attribute(tag: Tag[Msg], name: String): Option[String] =
    tag.attributes.collectFirst {
      case Attribute(`name`, value) => value
      case NamedAttribute(`name`) => ""
      case property: Property if property.name === name => property.valueOf.toString
    }

  def hasClass(tag: Tag[Msg], name: String): Boolean =
    attribute(tag, "class").exists(_.split(' ').contains(name))

  /** The text of an element and of the elements inside it. */
  def textOf(elem: Elem[Msg]): String = elem match {
    case Tag(_, _, children, _) => children.map(textOf).mkString
    case tyrian.Text(value) => value
    case _ => ""
  }

  /** The message that a click on the element sends, if it has a click handler. */
  def click(tag: Tag[Msg]): Option[Msg] =
    tag.attributes.collectFirst {
      case event: Event[dom.Event @unchecked, Msg @unchecked] if event.name === "click" =>
        event.msg(new dom.Event("click"))
    }

  def clicks(model: Model): List[Msg] = all(model).flatMap(click)

  /** Whether the handler of the event stops the default action of the browser, if the element has a handler. */
  def preventsDefault(tag: Tag[Msg], eventName: String): Option[Boolean] =
    tag.attributes.collectFirst {
      case event: Event[dom.Event @unchecked, Msg @unchecked] if event.name === eventName => event.preventDefault
    }

  /** The message that the element sends for an event of an input or a list, for example `input` or `change`,
    * when the value of the control is `value`.
    */
  def valueEvent(tag: Tag[Msg], eventName: String, value: String): Option[Msg] =
    tag.attributes.collectFirst {
      case event: Event[dom.Event @unchecked, Msg @unchecked] if event.name === eventName =>
        val domEvent = new dom.Event(eventName)
        // Node.js has no document, so the test gives the event a target that has only the value.
        val _        = js
          .Dynamic
          .global
          .Object
          .defineProperty(domEvent, "target", js.Dynamic.literal(value = js.Dynamic.literal(value = value)))
        event.msg(domEvent)
    }
}
