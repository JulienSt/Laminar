package com.raquo.laminar.tests

import com.raquo.laminar.api.L._
import com.raquo.laminar.nodes.ReactiveElement
import com.raquo.laminar.tags.HtmlTag
import com.raquo.laminar.utils.UnitSpec
import org.scalajs.dom

import scala.scalajs.js

class ChildHydrationSpec extends UnitSpec {

  it("retains the second parent when an unmount callback adopts the incoming child") {
    val slot = div()
    val destination = div()
    mount(div(slot, destination))
    val incoming = span("transferred")
    val first = span(onUnmountCallback(_ => destination.amend(incoming)))
    val current = Var[HtmlElement](first)
    slot.amend(child <-- current.signal)

    current.set(incoming)
    incoming.ref.parentNode shouldBe destination.ref
    incoming.maybeParent shouldBe Some(destination)
    slot.ref.childElementCount shouldBe 0
    first.maybeParent shouldBe None

    val next = span("next")
    current.set(next)
    slot.ref.firstElementChild shouldBe next.ref
    slot.ref.childElementCount shouldBe 1
    destination.ref.firstElementChild shouldBe incoming.ref
    incoming.maybeParent shouldBe Some(destination)
  }

  it("can move an incoming child from its existing parent when no callback claims it") {
    val incoming = span("shared")
    val source = div(incoming)
    val current = Var[HtmlElement](span("first"))
    val slot = div(child <-- current.signal)
    mount(div(source, slot))
    current.set(incoming)
    slot.ref.firstElementChild shouldBe incoming.ref
    source.ref.childElementCount shouldBe 0
    incoming.maybeParent shouldBe Some(slot)
  }

  private def relocatingChildTag(tag: String): HtmlTag[dom.html.Element] = {
    val constructor = js.Dynamic.global.Function("window", """
      return class extends window.HTMLElement {
        connectedCallback() {
          if (this.nextSibling) this.parentNode.appendChild(this);
        }
      }
    """)(dom.window)
    dom.window.customElements.define(tag, constructor)
    htmlTag[dom.html.Element](tag)
  }

  {
    it("does not mount a child moved outside its slot by its connected callback") {
      val tag = relocatingChildTag("laminar-relocated-slot-child")
      val original = span("original")
      val boundary = span("following")
      val parent = div()
      mount(parent)
      val changes = new EventBus[HtmlElement]
      parent.amend(child <-- changes.events)
      parent.amend(boundary)

      var mounts = 0
      val moved = tag(onMountCallback(_ => mounts += 1))
      changes.writer.onNext(moved)
      parent.ref.lastElementChild shouldBe moved.ref
      mounts shouldBe 0
      moved.maybeParent shouldBe None
      original.maybeParent shouldBe None

      val next = span("next")
      changes.writer.onNext(next)
      parent.ref.firstElementChild shouldBe next.ref
      next.maybeParent shouldBe Some(parent)
      next.ref.nextSibling shouldBe boundary.ref
      boundary.ref.nextSibling shouldBe moved.ref
    }
  }

  it("releases the previous reactive parent when its child misses the new slot") {
    val source = div()
    val destination = div()
    mount(div(source, destination))
    val changes = new EventBus[HtmlElement]
    val boundary = span("boundary")
    destination.amend(child <-- changes.events, boundary)
    var mounts = 0
    var unmounts = 0
    val tag = relocatingChildTag("laminar-relocated-owned-child")
    val moved = tag(onMountCallback(_ => mounts += 1), onUnmountCallback(_ => unmounts += 1))
    source.amend(moved)
    changes.writer.onNext(moved)

    source.ref.firstElementChild shouldBe null
    destination.ref.lastElementChild shouldBe moved.ref
    moved.maybeParent shouldBe None
    mounts shouldBe 1
    unmounts shouldBe 1
  }

  it("removes a child whose unmount callback puts it back into the previous parent it leaves after missing the new slot") {
    val source = div()
    val destination = div()
    mount(div(source, destination))
    val changes = new EventBus[HtmlElement]
    val boundary = span("boundary")
    destination.amend(child <-- changes.events, boundary)
    var mounts = 0
    var unmounts = 0
    val tag = relocatingChildTag("laminar-relocated-returning-child")
    lazy val moved: HtmlElement = tag(
      onMountCallback(_ => mounts += 1),
      onUnmountCallback { _ =>
        unmounts += 1
        source.amend(moved)
      }
    )
    source.amend(moved)

    withCollectedAirstreamErrors { errors =>
      changes.writer.onNext(moved)
      errors.toList shouldBe Nil
    }

    // #Note: leaving the previous parent wins over the callback, as in removeChild.
    moved.ref.parentNode shouldBe null
    moved.maybeParent shouldBe None
    ReactiveElement.isActive(moved) shouldBe false
    source.ref.childElementCount shouldBe 0
    mounts shouldBe 1
    unmounts shouldBe 1
  }
}
