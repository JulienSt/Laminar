package com.raquo.laminar.domapi

import com.raquo.airstream.core.AirstreamError
import com.raquo.laminar.nodes.{ChildNode, OwnerNode, ParentNode}
import org.scalajs.dom

import scala.scalajs.js.|

trait DomTree {

  protected val raw: DomTreeRaw

  /** If true, Laminar will report exceptions thrown by DOM operations
    * (as well as some aspects of Laminar DOM logic) to Airstream
    * unhandled errors. Otherwise, they will be swallowed.
    *
    * These exceptions happen when attempting to perform invalid DOM
    * operations, such as trying to make an element its own child.
    *
    * Prior to v18.0.0, Laminar would always swallow DOM operations
    * exceptions.
    *
    * Generally, this setting should not be disabled except temporarily
    * (e.g. to help with migration / debugging / testing).
    */
  var shouldReportDomErrors: Boolean = true

  def maybeReportDomError(e: dom.DOMException): Unit = {
    if (shouldReportDomErrors) {
      AirstreamError.sendUnhandledError(new DomError(s"${e.name}: ${e.message}"))
    }
  }

  def maybeReportDomError(message: String): Unit = {
    if (shouldReportDomErrors) {
      AirstreamError.sendUnhandledError(new DomError(message))
    }
  }

  // @Note End users, you should achieve your DOM manipulation goals using the many <-- and --> methods that Laminar offers.
  //  Those arrow methods are in fact very flexible. Only use the methods below when really needed, and even then, very carefully.
  //  The methods below are safe to use IFF you're not doing crazy stuff.
  //  - For example, don't mess with nodes managed by any other Laminar code such as `child <-- ...` or `children <-- ...`.
  //  - Also, avoid inserting / removing / moving RELEVANT nodes while any other DOM update operation is in process
  //    - You don't want to affect the DOM subtree that is being modified with your own ad hoc modifications
  //    - It should be ok to update UNRELATED nodes though
  //  If using these methods directly, you MUST provide the correct `owner` – the node whose lifecycle the inserted child will follow: pass `parent` to
  //  place the child like a static child of `parent`. Inserters pass their own leading sentinel node.

  /** Note: can also be used to move children, even within the same parent
    *
    * @param owner node that will own `child`'s subscriptions.
    *              - For static cases, this is typically `parent`
    *              - For dynamic inserters, this is typically the inserter's sentinel node.
    *
    * @return Whether child was successfully appended
    */
  def appendChild(
    parent: ParentNode.Base,
    owner: OwnerNode.Base,
    child: ChildNode.Base,
    slotName: String | Unit
  ): Boolean = {
    val nextParentAndOwner = Some((parent, owner))
    child.willSetParent(nextParentAndOwner)

    // 1. Update DOM
    child.applySlot(parent, slotName) // #TODO[Integrity] should we apply the slot before or after willSetParent?
    val maybeDomError = raw.appendChild(parent = parent.ref, child = child.ref)
    maybeDomError.foreach(maybeReportDomError)
    val appended = maybeDomError.isEmpty
    if (appended) {
      // 3. Update child
      child.setParent(nextParentAndOwner)
    }
    appended
  }

  /** Removes child from parent, and sets child's ownerNode to None too.
    *
    * @return Whether child was successfully removed */
  def removeChild(
    parent: ParentNode.Base,
    child: ChildNode.Base
  ): Boolean = {
    var removed = false
    if (child.ref.parentNode == parent.ref) {
      // The unmount callback may move the child away, or throw. The child leaves this parent either way.
      try child.willSetParent(maybeNextParentAndOwner = None)
      finally {
        if (child.ref.parentNode == parent.ref) {
          val maybeDomError = raw.removeChild(parent = parent.ref, child = child.ref)
          maybeDomError.foreach(maybeReportDomError)
        }
        removed = child.ref.parentNode != parent.ref
        if (removed && child.maybeParent.contains(parent)) {
          child.setParent(maybeNextParentAndOwner = None)
        }
      }
    }
    removed
  }

  /**
    * @param owner node that will own `newChild`'s subscriptions.
    *              - For static cases, this is typically `parent`
    *              - For dynamic inserters, this is typically the inserter's sentinel node.
    */
  def insertChildBefore(
    parent: ParentNode.Base,
    owner: OwnerNode.Base,
    newChild: ChildNode.Base,
    referenceChildRef: dom.Node,
    slotName: String | Unit
  ): Boolean = {
    val nextParentAndOwner = Some((parent, owner))
    newChild.willSetParent(nextParentAndOwner)
    newChild.applySlot(parent, slotName)
    val maybeDomError = raw.insertBefore(
      parent = parent.ref,
      newChild = newChild.ref,
      referenceChild = referenceChildRef
    )
    maybeDomError.foreach(maybeReportDomError)
    maybeDomError.isEmpty && attachInsertedChild(parent, owner, newChild)(newChild.ref.nextSibling == referenceChildRef)
  }

  /**
    * @param owner node that will own `newChild`'s subscriptions.
    *              - For static cases, this is typically `parent`
    *              - For dynamic inserters, this is typically the inserter's sentinel node.
    */
  def insertChildAfter(
    parent: ParentNode.Base,
    owner: OwnerNode.Base,
    newChild: ChildNode.Base,
    referenceChildRef: dom.Node,
    slotName: String | Unit
  ): Boolean = {
    val nextParentAndOwner = Some((parent, owner))
    newChild.willSetParent(nextParentAndOwner)
    newChild.applySlot(parent, slotName)
    val maybeDomError = raw.insertAfter(
      parent = parent.ref,
      newChild = newChild.ref,
      referenceChild = referenceChildRef
    )
    maybeDomError.foreach(maybeReportDomError)
    maybeDomError.isEmpty && attachInsertedChild(parent, owner, newChild)(referenceChildRef.nextSibling == newChild.ref)
  }

  /** Note: this method can also be used to move children,
    * even within the same parent
    *
    * @param owner node that will own `child`'s subscriptions.
    *              - For static cases, this is typically `parent`
    *              - For dynamic inserters, this is typically the inserter's sentinel node.
    *
    * @return Whether child was successfully inserted
    */
  def insertChildAtIndex(
    parent: ParentNode.Base,
    owner: OwnerNode.Base,
    child: ChildNode.Base,
    index: Int,
    slotName: String | Unit
  ): Boolean = {
    var inserted = false
    val nextParentAndOwner = Some((parent, owner))

    child.willSetParent(nextParentAndOwner)
    child.applySlot(parent, slotName)

    val children = parent.ref.childNodes
    val maybeDomError = if (index < children.length) {
      val referenceChild = children(index)
      raw.insertBefore(
        parent = parent.ref,
        newChild = child.ref,
        referenceChild = referenceChild
      )
    } else {
      raw.appendChild(parent = parent.ref, child = child.ref)
    }
    maybeDomError.foreach(maybeReportDomError)
    inserted = maybeDomError.isEmpty

    if (inserted) {
      child.setParent(nextParentAndOwner)
    }

    inserted
  }

  /** Note: Does nothing if `oldChild` was not found in parent's children, or if `oldChild==newChild`
    *
    * @param owner node that will own `newChild`'s subscriptions.
    *              - For static cases, `owner` is typically `parent`
    *              - For dynamic inserters, `owner` is typically the inserter's sentinel node.
    *              - If `newChild eq oldChild`, nothing is done, and `owner` is ignored.
    *
    * @return Whether child was replaced
    */
  def replaceChild(
    parent: ParentNode.Base,
    owner: OwnerNode.Base,
    oldChild: ChildNode.Base,
    newChild: ChildNode.Base,
    slotName: String | Unit
  ): Boolean = {
    var replaced = false
    if (oldChild ne newChild) {
      if (oldChild.maybeParent.contains(parent)) {
        val newChildNextParentAndOwner = Some((parent, owner))
        val incomingParent = newChild.ref.parentNode
        val before = oldChild.ref.previousSibling

        oldChild.willSetParent(maybeNextParentAndOwner = None)
        // The outgoing child's unmount callback may have given the incoming child to another
        // parent, or moved the outgoing child itself away. Each stays where it was put.
        val transferred = newChild.ref.parentNode != incomingParent
        val oldLeft = oldChild.ref.parentNode != parent.ref
        if (!transferred) {
          newChild.willSetParent(newChildNextParentAndOwner)
          newChild.applySlot(parent, slotName)
        }

        val maybeDomError = if (transferred) {
          if (oldLeft) None else raw.removeChild(parent = parent.ref, child = oldChild.ref)
        } else if (oldLeft) {
          // The incoming child takes the place the outgoing one left.
          val referenceChild = if (before == null) parent.ref.firstChild else before.nextSibling
          raw.insertBefore(parent = parent.ref, newChild = newChild.ref, referenceChild = referenceChild)
        } else {
          raw.replaceChild(
            parent = parent.ref,
            newChild = newChild.ref,
            oldChild = oldChild.ref
          )
        }
        maybeDomError.foreach(maybeReportDomError)

        if (maybeDomError.isEmpty) {
          if (oldChild.maybeParent.contains(parent)) oldChild.setParent(maybeNextParentAndOwner = None)
          replaced = !transferred &&
            attachInsertedChild(parent, owner, newChild)(newChild.ref.previousSibling == before)
        }
      }
    }
    replaced
  }

  /** A custom element's connected callback runs inside the native insertion and can move the child.
    * Mount it only where it was placed. A child that left its slot also leaves its previous Laminar parent.
    */
  private def attachInsertedChild(
    parent: ParentNode.Base,
    owner: OwnerNode.Base,
    child: ChildNode.Base
  )(
    inPosition: => Boolean
  ): Boolean = {
    val attached = child.ref.parentNode == parent.ref && inPosition
    if (attached) {
      child.setParent(Some((parent, owner)))
    } else {
      child.maybeParent.filter(_.ref != child.ref.parentNode).foreach { previous =>
        child.willSetParent(None)
        // An unmount callback can hand the child to a new owner, who then keeps it.
        // The parent it leaves does not take it back.
        if (child.maybeParent.contains(previous)) {
          if (previous.ref == child.ref.parentNode) {
            raw.removeChild(parent = previous.ref, child = child.ref).foreach(maybeReportDomError)
          }
          child.setParent(None)
        }
      }
    }
    attached
  }
}
