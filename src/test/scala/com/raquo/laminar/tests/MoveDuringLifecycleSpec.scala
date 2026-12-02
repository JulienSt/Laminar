package com.raquo.laminar.tests

import com.raquo.airstream.core.AirstreamError
import com.raquo.laminar.api.L._
import com.raquo.laminar.domapi.DomApi
import com.raquo.laminar.inserters.Inserter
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

  it("an element moved into a mounted parent while its own parent mounts, before its turn, mounts once") {
    val tracker = createEventTracker()
    val label = Var("a")
    val target = div()
    val root = div(target)
    mount(root)
    val e = tracker.createSpan("e", tracker.text("e", label.signal))
    // The mover precedes `e`, so it runs before the mounting parent reaches `e`.
    val mover = div(onMountCallback(_ => target.amend(e)))
    val host = div(mover, e)
    tracker.clear()

    // --

    root.amend(host)
    label.set("b")

    tracker.assertEvents(
      _.mounted("e"),
      _.textUpdated("e", "a"),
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

  it("an element moved into a mounted parent while its own parent unmounts, after its turn, mounts again") {
    val tracker = createEventTracker()
    val label = Var("a")
    val target = div()
    val e = tracker.createSpan("e", tracker.text("e", label.signal))
    var moved = false
    // The mover follows `e`, so it runs after the unmounting parent has unmounted `e`.
    val mover = div(onUnmountCallback { _ =>
      if (!moved) {
        moved = true
        target.amend(e)
      }
    })
    val host = div(e, mover)
    val showHost = Var(true)
    mount(div(child.maybe <-- showHost.signal.map(if (_) Some(host) else None), target))
    tracker.clear()

    // --

    showHost.set(false)
    label.set("b")

    tracker.assertEvents(
      _.unmounted("e"),
      _.mounted("e"),
      _.textUpdated("e", "b")
    )
    e.ref.parentNode shouldBe target.ref
    ReactiveElement.isActive(e) shouldBe true
    tracker.clear()

    // --

    showHost.set(true)

    tracker.assertNoEvents
    e.ref.parentNode shouldBe target.ref
    tracker.clear()

    // --

    unmount()

    tracker.assertEvents(
      _.unmounted("e")
    )
    tracker.clear()
  }

  it("an element moved into a mounted parent by its own unmount callback mounts there after that unmount") {
    val tracker = createEventTracker()
    val label = Var("a")
    val target = div()
    val e = tracker.createSpan("e", tracker.text("e", label.signal))
    e.amend(onUnmountCallback(_ => target.amend(e)))
    val items = Var(List(e))
    mount(div(div(children <-- items.signal), target))
    tracker.clear()

    // --

    withCollectedAirstreamErrors { errors =>
      items.set(Nil)
      label.set("b")

      tracker.assertEvents(
        _.unmounted("e"),
        _.mounted("e"),
        _.textUpdated("e", "b")
      )
      errors.toList shouldBe Nil
    }
    e.ref.parentNode shouldBe target.ref
    e.maybeParent shouldBe Some(target)
    ReactiveElement.isActive(e) shouldBe true
    tracker.clear()

    // --

    unmount()

    tracker.assertEvents(
      _.unmounted("e")
    )
    ReactiveElement.isActive(e) shouldBe false
    tracker.clear()
  }

  it("an element moved into an unmounted parent by its own unmount callback stays unmounted until that parent mounts") {
    val tracker = createEventTracker()
    val target = div()
    val e = tracker.createSpan("e")
    e.amend(onUnmountCallback(_ => target.amend(e)))
    val items = Var(List(e))
    mount(div(children <-- items.signal))
    tracker.clear()

    // --

    withCollectedAirstreamErrors { errors =>
      items.set(Nil)

      tracker.assertEvents(
        _.unmounted("e")
      )
      errors.toList shouldBe Nil
    }
    e.ref.parentNode shouldBe target.ref
    e.maybeParent shouldBe Some(target)
    ReactiveElement.isActive(e) shouldBe false
    tracker.clear()

    // --

    unmount()
    mount(target)

    tracker.assertEvents(
      _.mounted("e")
    )
    tracker.clear()

    // --

    unmount()

    tracker.assertEvents(
      _.unmounted("e")
    )
    tracker.clear()
  }

  it("an element put back into the parent it is being removed from by its own unmount callback is still removed") {
    val tracker = createEventTracker()
    val label = Var("a")
    val parent = div()
    val e = tracker.createSpan("e", tracker.text("e", label.signal))
    e.amend(onUnmountCallback(_ => parent.amend(e)))
    mount(div(parent.amend(e)))
    tracker.clear()

    // --

    withCollectedAirstreamErrors { errors =>
      DomApi.removeChild(parent, e) shouldBe true
      label.set("b")

      // #Note: the removal under way wins: whoever removes it (e.g. `children <--`)
      //  no longer tracks the element in this parent.
      tracker.assertEvents(
        _.unmounted("e")
      )
      errors.toList shouldBe Nil
    }
    e.ref.parentNode shouldBe null
    e.maybeParent shouldBe None
    ReactiveElement.isActive(e) shouldBe false
    tracker.clear()

    // --

    unmount()

    tracker.assertNoEvents
  }

  it("an element moved into a mounted parent by its own unmount callback while its parent unmounts mounts there") {
    val tracker = createEventTracker()
    val label = Var("a")
    val target = div()
    val e = tracker.createSpan("e", tracker.text("e", label.signal))
    e.amend(onUnmountCallback(_ => target.amend(e)))
    val host = div(e)
    val showHost = Var(true)
    mount(div(child.maybe <-- showHost.signal.map(if (_) Some(host) else None), target))
    tracker.clear()

    // --

    withCollectedAirstreamErrors { errors =>
      showHost.set(false)
      label.set("b")

      tracker.assertEvents(
        _.unmounted("e"),
        _.mounted("e"),
        _.textUpdated("e", "b")
      )
      errors.toList shouldBe Nil
    }
    e.ref.parentNode shouldBe target.ref
    e.maybeParent shouldBe Some(target)
    ReactiveElement.isActive(e) shouldBe true
    tracker.clear()

    // --

    showHost.set(true)

    tracker.assertNoEvents
    e.ref.parentNode shouldBe target.ref
    tracker.clear()

    // --

    unmount()

    tracker.assertEvents(
      _.unmounted("e")
    )
    ReactiveElement.isActive(e) shouldBe false
    tracker.clear()
  }

  it("a nested group that its own source moves into a mounted parent while it unmounts mounts there") {
    val tracker = createEventTracker()
    val label = Var("a")
    val target = div()
    val e = tracker.createSpan("e", tracker.text("e", label.signal))
    var moved = false
    lazy val inserter: Inserter = child <-- EventStream.fromCustomSource[Span](
      start = (fireValue, _, _, _) => fireValue(e),
      stop = _ => if (!moved) { moved = true; target.amend(inserter) }
    )
    val host = div(inserter)
    val showHost = Var(true)
    mount(div(child.maybe <-- showHost.signal.map(if (_) Some(host) else None), target))
    tracker.clear()

    // --

    withCollectedAirstreamErrors { errors =>
      showHost.set(false)
      label.set("b")

      // #Note: the content follows the group's sentinel, whose unmount is already under way
      //  when the source moves the group, as for an element moved by its own unmount callback.
      tracker.assertEvents(
        _.unmounted("e"),
        _.mounted("e"),
        _.textUpdated("e", "b")
      )
      errors.toList shouldBe Nil
    }
    e.ref.parentNode shouldBe target.ref
    e.maybeParent shouldBe Some(target)
    ReactiveElement.isActive(e) shouldBe true
    tracker.clear()

    // --

    unmount()

    tracker.assertEvents(
      _.unmounted("e")
    )
    ReactiveElement.isActive(e) shouldBe false
    tracker.clear()
  }

  it("a nested group that its own source moves into a mounted parent while a list removes it stays mounted there") {
    val tracker = createEventTracker()
    val label = Var("a")
    val target = div()
    val e = tracker.createSpan("e", tracker.text("e", label.signal))
    var moved = false
    lazy val inserter: Inserter = child <-- EventStream.fromCustomSource[Span](
      start = (fireValue, _, _, _) => { tracker.logRaw("source-start"); fireValue(e) },
      stop = _ => if (!moved) { moved = true; target.amend(inserter) }
    )
    val items = Var(List(inserter))
    mount(div(div(children <-- items.signal), target))
    tracker.clear()

    // --

    withCollectedAirstreamErrors { errors =>
      items.set(Nil)
      label.set("b")

      tracker.assertEvents(
        _.rawEvent("source-start"), // the inserter runs again where the group went
        _.textUpdated("e", "b")
      )
      errors.toList shouldBe Nil
    }
    e.ref.parentNode shouldBe target.ref
    e.maybeParent shouldBe Some(target)
    ReactiveElement.isActive(e) shouldBe true
    tracker.clear()

    // --

    unmount()

    tracker.assertEvents(
      _.unmounted("e")
    )
    ReactiveElement.isActive(e) shouldBe false
    tracker.clear()
  }

  it("an element whose mount fails in the parent its own unmount callback moved it to is released there") {
    val tracker = createEventTracker()
    val label = Var("a")
    val rejected = new IllegalStateException("rejected mount")
    val target = div()
    val recovery = div()
    var moved = false
    val e = tracker.createSpan("e", tracker.text("e", label.signal))
    e.amend(
      // The release of the failed mount moves the node out of Laminar's sight.
      onUnmountCallback { _ =>
        if (!moved) { moved = true; target.amend(e) }
        else { val _ = recovery.ref.appendChild(e.ref) }
      },
      onMountCallback(_ => if (moved) throw rejected)
    )
    val items = Var(List(e))
    mount(div(div(children <-- items.signal), target))
    tracker.clear()

    // --

    withCollectedAirstreamErrors { errors =>
      items.set(Nil)
      label.set("b")

      tracker.assertEvents(
        _.unmounted("e"),
        _.mounted("e"), // the failed mount, released right away
        _.unmounted("e")
      )
      errors.toList shouldBe List(AirstreamError.ObserverError(rejected))
    }
    e.ref.parentNode shouldBe recovery.ref
    e.maybeParent shouldBe None
    ReactiveElement.isActive(e) shouldBe false
    tracker.clear()

    // --

    withCollectedAirstreamErrors { errors =>
      unmount()

      tracker.assertNoEvents
      errors.toList shouldBe Nil
    }
  }

  it("a `child <--` swap whose outgoing element moves itself into a mounted parent inserts the incoming one") {
    val tracker = createEventTracker()
    val target = div()
    var moved = false
    val e = tracker.createSpan("e")
    e.amend(onUnmountCallback(_ => if (!moved) { moved = true; target.amend(e) }))
    val f = tracker.createSpan("f")
    val showE = Var(true)
    val host = div(child <-- showE.signal.map(if (_) e else f))
    mount(div(host, target))
    tracker.clear()

    // --

    withCollectedAirstreamErrors { errors =>
      showE.set(false)

      tracker.assertEvents(
        _.unmounted("e"),
        _.mounted("e"),
        _.mounted("f")
      )
      errors.toList shouldBe Nil
    }
    host.ref.childNodes.length shouldBe 2 // sentinel, f
    host.ref.lastChild shouldBe f.ref
    f.maybeParent shouldBe Some(host)
    e.ref.parentNode shouldBe target.ref
    e.maybeParent shouldBe Some(target)
    ReactiveElement.isActive(e) shouldBe true
    tracker.clear()

    // --

    showE.set(true)

    tracker.assertEvents(
      _.unmounted("f")
    )
    host.ref.childNodes.length shouldBe 2 // sentinel, e
    host.ref.lastChild shouldBe e.ref
    tracker.clear()

    // --

    unmount()

    tracker.assertEvents(
      _.unmounted("e")
    )
    tracker.clear()
  }

  it("a `child <--` swap whose outgoing element moves itself into an unmounted parent inserts the incoming one") {
    val tracker = createEventTracker()
    val target = div()
    val e = tracker.createSpan("e")
    e.amend(onUnmountCallback(_ => target.amend(e)))
    val f = tracker.createSpan("f")
    val showE = Var(true)
    val host = div(child <-- showE.signal.map(if (_) e else f))
    mount(div(host))
    tracker.clear()

    // --

    withCollectedAirstreamErrors { errors =>
      showE.set(false)

      tracker.assertEvents(
        _.unmounted("e"),
        _.mounted("f")
      )
      errors.toList shouldBe Nil
    }
    host.ref.childNodes.length shouldBe 2 // sentinel, f
    host.ref.lastChild shouldBe f.ref
    f.maybeParent shouldBe Some(host)
    e.ref.parentNode shouldBe target.ref
    e.maybeParent shouldBe Some(target)
    ReactiveElement.isActive(e) shouldBe false
    tracker.clear()

    // --

    showE.set(true)

    tracker.assertEvents(
      _.unmounted("f"),
      _.mounted("e")
    )
    host.ref.lastChild shouldBe e.ref
    tracker.clear()
  }

  it("a `child <--` swap whose outgoing element takes itself out of the tree inserts the incoming one") {
    val tracker = createEventTracker()
    val e = tracker.createSpan("e")
    e.amend(onUnmountCallback(node => { val _ = node.ref.parentNode.removeChild(node.ref) }))
    val f = tracker.createSpan("f")
    val showE = Var(true)
    val host = div(child <-- showE.signal.map(if (_) e else f))
    mount(div(host))
    tracker.clear()

    // --

    withCollectedAirstreamErrors { errors =>
      showE.set(false)

      tracker.assertEvents(
        _.unmounted("e"),
        _.mounted("f")
      )
      errors.toList shouldBe Nil
    }
    host.ref.childNodes.length shouldBe 2 // sentinel, f
    host.ref.lastChild shouldBe f.ref
    e.ref.parentNode shouldBe null
    e.maybeParent shouldBe None
    ReactiveElement.isActive(e) shouldBe false
    tracker.clear()

    // --

    showE.set(true)

    tracker.assertEvents(
      _.unmounted("f"),
      _.mounted("e")
    )
    host.ref.lastChild shouldBe e.ref
    tracker.clear()
  }

  it("a plain `child <--` swap unmounts the outgoing element, then mounts the incoming one in its place") {
    val tracker = createEventTracker()
    val e = tracker.createSpan("e")
    val f = tracker.createSpan("f")
    val showE = Var(true)
    val host = div(child <-- showE.signal.map(if (_) e else f))
    mount(div(host))
    tracker.clear()

    // --

    withCollectedAirstreamErrors { errors =>
      showE.set(false)

      tracker.assertEvents(
        _.unmounted("e"),
        _.mounted("f")
      )
      errors.toList shouldBe Nil
    }
    host.ref.childNodes.length shouldBe 2 // sentinel, f
    host.ref.lastChild shouldBe f.ref
    e.ref.parentNode shouldBe null
    e.maybeParent shouldBe None
    tracker.clear()
  }

  it("a nested group that its own source puts back into the list parent removing it is still removed") {
    val tracker = createEventTracker()
    val e = tracker.createSpan("e")
    var putBack = false
    val items = Var(List.empty[Inserter])
    val listParent = div(children <-- items.signal)
    lazy val inserter: Inserter = child <-- EventStream.fromCustomSource[Span](
      start = (fireValue, _, _, _) => fireValue(e),
      stop = _ => if (!putBack) { putBack = true; listParent.amend(inserter) }
    )
    mount(div(listParent))
    val subscriptionsWithoutGroup = ReactiveElement.numDynamicSubscriptions(listParent, includeInserters = true)
    items.set(List(inserter))
    tracker.clear()

    // --

    withCollectedAirstreamErrors { errors =>
      items.set(Nil)

      // #Note: the removal under way wins, as for an element put back by its unmount callback.
      tracker.assertEvents(
        _.unmounted("e")
      )
      errors.toList shouldBe Nil
    }
    e.ref.parentNode shouldBe null
    ReactiveElement.isActive(e) shouldBe false
    ReactiveElement.numDynamicSubscriptions(listParent, includeInserters = true) shouldBe subscriptionsWithoutGroup
    tracker.clear()

    // --

    withCollectedAirstreamErrors { errors =>
      unmount()

      tracker.assertNoEvents
      errors.toList shouldBe Nil
    }
  }
}
