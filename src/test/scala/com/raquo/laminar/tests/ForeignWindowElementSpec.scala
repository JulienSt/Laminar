package com.raquo.laminar.tests

import com.raquo.laminar.api.L._
import com.raquo.laminar.api.L.{svg => s}
import com.raquo.laminar.utils.UnitSpec
import org.scalajs.dom

class ForeignWindowElementSpec extends UnitSpec {

  private def otherDocument(): dom.Document = {
    val frame = dom.document.createElement("iframe").asInstanceOf[dom.HTMLIFrameElement]
    dom.document.body.appendChild(frame)
    frame.contentDocument
  }

  it("wraps an HTML element created in another window's document") {
    val foreign = otherDocument().createElement("div")
    foreign.isInstanceOf[dom.Element] shouldBe false // it belongs to the other window's classes

    val wrapped = foreignHtmlElement(foreign, div)
    wrapped.amend(cls := "adopted")
    wrapped.ref shouldBe foreign
    foreign.getAttribute("class") shouldBe "adopted"
  }

  it("wraps an SVG element created in another window's document") {
    val foreign = otherDocument().createElementNS("http://www.w3.org/2000/svg", "circle")
    val wrapped = foreignSvgElement(foreign, s.circle)
    wrapped.ref shouldBe foreign
  }

  it("still refuses an element of the wrong kind") {
    val foreign = otherDocument().createElementNS("http://www.w3.org/2000/svg", "circle")
    intercept[Exception](foreignHtmlElement(foreign, div))
  }
}
