package com.raquo.laminar.nodes

import com.raquo.airstream.ownership.TransferableSubscription
import org.scalajs.dom

import scala.util.Using

/** A reactive [[ChildNode]] that manages its subscriptions.
  *
  * Pre-v18, this logic used to live in [[ReactiveElement]]
  *  - But now [[SentinelNode]] needs this functionality as well
  *  - Note that `dynamicOwner` was also moved into [[OwnerNode]]
  *
  * Which nodes ARE [[ReactiveChildNode]]?
  *  - [[ReactiveElement]]
  *  - [[SentinelNode]]
  *
  * Which nodes ARE NOT [[ReactiveChildNode]]?
  *  - [[RootNode]] - not a child node
  *  - [[TextNode]] - has no subscriptions
  *  - [[CommentNode]] (except its subclass [[SentinelNode]]) - has no subscriptions
  *
  *
  */
trait ReactiveChildNode[+Ref <: dom.Node]
extends ChildNode[Ref]
with OwnerNode[Ref] {

  // @Warning[Fragile] deactivate should not need an isActive guard.
  //  If Laminar starts to cause exceptions here, we need to find the root cause.
  /** This subscription activates and deactivates this node's subscriptions when mounting and
    * unmounting this node. In terms of memory management it's ok because a detached node will
    * not have any active subscriptions here.
    */
  private val pilotSubscription: TransferableSubscription = new TransferableSubscription(
    activate = () => {
      val parent = maybeParent
      val alreadyActive = dynamicOwner.isActive
      try {
        dynamicOwner.activate()
        // Requested during the owner's own deactivation, it runs once that has completed.
        isActivationDeferred = alreadyActive
      } catch {
        case failure: Throwable =>
          // A subscription that failed to start leaves the ones before it running.
          // Release them, keep the original failure.
          Using.resource(failure)(cause => throw cause)(using _ => {
            if (!alreadyActive && dynamicOwner.isActive && maybeParent == parent) {
              try dynamicOwner.deactivate()
              finally parent.foreach { original =>
                if (maybeParent.contains(original) && (ref.parentNode ne original.ref)) forgetParent()
              }
            }
          })
      }
    },
    deactivate = () => {
      if (isActivationReleased) {
        isActivationReleased = false
      } else {
        try dynamicOwner.deactivate()
        catch {
          case failure: Throwable if isActivationDeferred && !dynamicOwner.isActive =>
            // The deferred activation failed and the owner released it: nothing is left to
            // deactivate. As after a failed activation, a node moved away leaves its parent.
            isActivationReleased = true
            maybeParent.foreach { parent => if (ref.parentNode ne parent.ref) forgetParent() }
            throw failure
        } finally isActivationDeferred = false
      }
    }
  )

  /** Set while an activation requested during the owner's deactivation waits for it to complete. */
  private var isActivationDeferred = false

  /** Set when that deferred activation failed; the pilot's next deactivation has nothing to do. */
  private var isActivationReleased = false

  /** The parent this node is being detached from while its unmount callbacks run. */
  private var leavingParent: Option[ParentNode.Base] = None

  /** Drop the parent record of a node moved away natively, without touching the pilot,
    * which is in the middle of its own transition.
    */
  private def forgetParent(): Unit = super.setParent(None)

  /** Note: This can be called even if the owner does not change. */
  override private[laminar] def willSetParent(
    maybeNextParentAndOwner: Option[(ParentNode.Base, OwnerNode.Base)]
  ): Unit = {
    // - For unmounting, we want to disable the subscriptions and run the unmount hooks
    //   while the element is still mounted – that's our current contract.
    // - For all other cases, we call `setPilotOwner` AFTER the node was moved/re-owned,
    //   in `setParent`.
    // - Note: `setPilotOwner` is a no-op if the owner does not change.
    if (isUnmounting(maybeNextParentAndOwner)) {
      val outerLeavingParent = leavingParent
      if (maybeNextParentAndOwner.isEmpty) leavingParent = maybeParent
      try setPilotOwner(maybeNextParentAndOwner)
      finally leavingParent = outerLeavingParent
    }
  }

  /** Don't call setParent directly – willSetParent will not be called.
    * Use the methods defined in [[com.raquo.laminar.domapi.DomTree]] instead.
    */
  override private[laminar] def setParent(
    maybeNextParentAndOwner: Option[(ParentNode.Base, OwnerNode.Base)]
  ): Unit = {
    super.setParent(maybeNextParentAndOwner)
    // - An unmount callback that puts this node back into the parent it is being detached
    //   from does not mount it there: the detaching caller removes it right after.
    // - This `setPilotOwner` call below handles every owner change that `willSetParent` didn't.
    // - If `willSetParent` handled it, then the owner is already set, and this is a no-op.
    // - For the mounting case, we want the subscriptions to activate and the
    //   mount hooks to run AFTER the node was moved to its new location.
    setPilotOwner(maybeNextParentAndOwner.filterNot(next => leavingParent.contains(next._1)))
  }

  private def isUnmounting(
    maybeNextParentAndOwner: Option[(ParentNode.Base, OwnerNode.Base)]
  ): Boolean = {
    dynamicOwner.isActive && !maybeNextParentAndOwner.exists(_._2.dynamicOwner.isActive)
  }

  private def setPilotOwner(
    maybeNextParentAndOwner: Option[(ParentNode.Base, OwnerNode.Base)]
  ): Unit = {
    // Both branches are no-ops if the owner does not change.
    maybeNextParentAndOwner.fold(
      ifEmpty = pilotSubscription.clearOwner()
    ) { nextParentAndOwner =>
      pilotSubscription.setOwner(nextParentAndOwner._2.dynamicOwner)
    }
  }
}
