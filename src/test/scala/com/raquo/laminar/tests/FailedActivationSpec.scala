package com.raquo.laminar.tests

import com.raquo.laminar.api.L.*
import org.scalajs.dom
import org.scalatest.funsuite.AnyFunSuite

import scala.scalajs.js

final class FailedActivationSpec extends AnyFunSuite {
  test("a failed pilot activation releases the subscriptions it started") {
    val label = Var("before")
    val rejected = new IllegalStateException("rejected mount")
    val recovery = div()
    val child = span(
      text <-- label.signal,
      onUnmountCallback(node => { val _ = recovery.ref.appendChild(node.ref) }),
      onMountCallback(_ => throw rejected)
    )
    val parent = div()
    val lifetime = renderDetached(parent, activateNow = true)
    try {
      assert(intercept[IllegalStateException](parent.amend(child)) eq rejected)
      label.set("later")
      assert(child.ref.textContent == "before")
      assert(!com.raquo.laminar.nodes.ReactiveElement.isActive(child))
      assert(child.ref.parentNode == recovery.ref && child.maybeParent.isEmpty)
    } finally lifetime.deactivate()
  }
}
