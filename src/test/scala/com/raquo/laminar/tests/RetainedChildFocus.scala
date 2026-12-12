package com.raquo.laminar.tests

import com.raquo.laminar.api.L._
import org.scalajs.dom

import scala.scalajs.js

/** Browser regression. jsdom does not model focus during an atomic DOM move.
  * Run Test / fastLinkJS with scalaJSUseTestModuleInitializer disabled and
  * scalaJSUseMainModuleInitializer enabled in Test, then load main.js in a body.
  */
object RetainedChildFocus {

  def main(args: Array[String]): Unit = {
    checkReorder(atomic = true)
    checkReorder(atomic = false)
    dom.document.title = "RetainedChildFocus passed"
  }

  private def checkReorder(atomic: Boolean): Unit = {
    val order = Var(List("b", "a"))
    val file = input(typ := "file")
    val outside = button("outside")
    val rows = order.signal.splitSeq(identity) { row =>
      tr(td(row.key), td(if (row.key == "a") file else input()))
    }
    val body = tbody(children <-- rows)
    if (!atomic) {
      body.ref.asInstanceOf[js.Dynamic].moveBefore = js.undefined
    }
    val root = render(dom.document.body, div(outside, table(body)))
    val transfer = js.Dynamic.newInstance(js.Dynamic.global.DataTransfer)()
    val selected = js.Dynamic.newInstance(js.Dynamic.global.File)(js.Array("test"), "upload.txt")
    transfer.items.add(selected)
    file.ref.asInstanceOf[js.Dynamic].files = transfer.files

    def checkRows(expected: String): Unit = {
      assert(body.ref.textContent == expected)
      assert(body.ref.querySelector("input[type=file]") eq file.ref)
      assert(file.ref.files(0) eq selected)
    }

    try {
      checkRows("ba")
      file.ref.focus()
      assert(dom.document.activeElement eq file.ref)
      order.set(List("a", "b"))
      checkRows("ab")
      if (atomic) {
        assert(dom.document.activeElement eq file.ref, s"Focus moved to ${dom.document.activeElement.tagName}")
      }

      outside.ref.focus()
      order.set(List("b", "a"))
      checkRows("ba")
      assert(dom.document.activeElement eq outside.ref)
      order.set(List("a", "b"))
      checkRows("ab")
      assert(dom.document.activeElement eq outside.ref)
      order.set(Nil)
      assert(body.ref.textContent.isEmpty)
      assert(dom.document.activeElement eq outside.ref)
    } finally {
      root.unmount()
    }
  }
}
