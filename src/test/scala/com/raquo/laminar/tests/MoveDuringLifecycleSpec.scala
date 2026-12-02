package com.raquo.laminar.tests

import com.raquo.laminar.api.L._
import com.raquo.laminar.nodes.ReactiveElement
import com.raquo.laminar.utils.UnitSpec

/** An element moved between parents, also while a parent mounts or unmounts, ends in the
  * mount state of its final parent, with every mount matched by one unmount.
  */
class MoveDuringLifecycleSpec extends UnitSpec {

  it("an element moved between two mounted parents keeps its subscriptions without remounting") {
    val tracker = createEventTracker()
    val label = Var("a")
    val e = tracker.createSpan("e", tracker.text("e", label.signal))
    val source = div()
    val target = div()
    mount(div(source.amend(e), target))
    tracker.clear()

    // --

    target.amend(e)
    label.set("b")

    tracker.assertEvents(
      _.textUpdated("e", "b")
    )
    e.ref.parentNode shouldBe target.ref
    ReactiveElement.isActive(e) shouldBe true
    tracker.clear()

    // --

    unmount()

    tracker.assertEvents(
      _.unmounted("e")
    )
    tracker.clear()
  }
}
