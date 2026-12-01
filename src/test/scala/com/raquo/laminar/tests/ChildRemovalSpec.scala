package com.raquo.laminar.tests

import com.raquo.laminar.api.L._
import com.raquo.laminar.domapi.DomApi
import com.raquo.laminar.utils.UnitSpec

class ChildRemovalSpec extends UnitSpec {

  it("leaves a child with the parent its unmount callback moved it to") {
    val other = div()
    val parent = div()
    val child = span(onUnmountCallback(node => { val _ = other.ref.appendChild(node.ref) }))
    mount(div(parent.amend(child), other))

    DomApi.removeChild(parent, child) shouldBe true
    child.ref.parentNode shouldBe other.ref
    parent.ref.childElementCount shouldBe 0
    child.maybeParent shouldBe None
  }

  it("removes the child before passing on a failure of its unmount callback") {
    val failure = new IllegalStateException("unmount failed")
    val parent = div()
    val child = span(onUnmountCallback(_ => throw failure))
    mount(div(parent.amend(child)))

    val thrown = intercept[IllegalStateException](DomApi.removeChild(parent, child))
    (thrown eq failure) shouldBe true
    parent.ref.childElementCount shouldBe 0
    child.maybeParent shouldBe None
  }

  it("names a MathML tag the way the browser does") {
    val element = mathml.mathTag()
    element.tag.jsTagName shouldBe element.ref.tagName
  }
}
