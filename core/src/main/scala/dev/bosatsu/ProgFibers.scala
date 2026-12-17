package dev.bosatsu

import cats.data.NonEmptyList
import dev.bosatsu.Value.{
  ExternalValue,
  FnValue,
  ProductValue,
  SumValue,
  UnitValue
}
import java.math.BigInteger
import scala.collection.mutable
import scala.util.control.NonFatal

/** Runs `Bosatsu/Prog` values on cooperative fibers and implements the
  * externals of `Bosatsu/Prog/Concurrent`.
  *
  * One thread runs every fiber of a run, so each method below is one scheduler
  * transition in the sense of the TLA+ models in docs/design/prog-concurrency:
  * nothing else can observe a fiber between the steps of a transition. Host
  * effects stay synchronous here. Only `sleep`, joins, `cede` and `compute` let
  * another fiber run.
  *
  * The protocol, from
  * docs/src/main/paradox/design-docs/prog_concurrency_design.md:
  *   - `scoped` masks cancellation for `acquire` and `settle`, commits the
  *     children `start` reserved once the settlement frame is installed, and
  *     hands `finish` the body outcome and the settlement result (ProgScope).
  *   - A fiber publishes one immutable outcome with an increasing sequence
  *     number. A waiter compares those numbers when it resumes, not when it is
  *     woken (ProgPair).
  *   - A public wait is admitted only if it leaves the wait graph, including
  *     the mandatory owner-to-child edges, acyclic (ProgJoins).
  *   - A run owns the handles and child processes its program acquired and
  *     releases the ones still open before it returns ("What a run owns").
  */
private[bosatsu] object ProgFibers {
  val TagPure = 0
  val TagRaise = 1
  val TagFlatMap = 2
  val TagRecover = 3
  val TagApplyFix = 4
  val TagEffect = 5
  // The two tags below are private to this runner. Programs cannot build
  // them: a request only comes from the externals in this file.
  private val TagRequest = 6
  private val TagCancel = 7

  // enum Outcome: Canceled, Errored(error), Succeeded(value)
  private val OutcomeErrored = 1
  private val OutcomeSucceeded = 2
  private val Canceled: Value = SumValue(0, UnitValue)
  private def errored(e: Value): Value =
    SumValue(OutcomeErrored, ProductValue.single(e))
  private def succeeded(a: Value): Value =
    SumValue(OutcomeSucceeded, ProductValue.single(a))

  // enum First: LeftFirst(result), RightFirst(result)
  private def leftFirst(out: Value): Value =
    SumValue(0, ProductValue.single(out))
  private def rightFirst(out: Value): Value =
    SumValue(1, ProductValue.single(out))

  // enum WaitMode: Observe, CancelAndWait
  private val WaitModeCancelAndWait = 1

  // enum JoinError: CyclicJoin. A single constructor without fields is unit.
  private val CyclicJoin: Value = UnitValue

  private val CancelProg: Value = SumValue(TagCancel, UnitValue)
  private val PureUnit: Value = pure(UnitValue)

  private def pure(a: Value): Value =
    SumValue(TagPure, ProductValue.single(a))

  private def raise(e: Value): Value =
    SumValue(TagRaise, ProductValue.single(e))

  private def callFn1(fn: Value, arg: Value): Value =
    fn.asFn(NonEmptyList(arg, Nil))

  private def callFn2(fn: Value, a: Value, b: Value): Value =
    fn.asFn(NonEmptyList(a, b :: Nil))

  sealed private trait Request derives CanEqual
  private object Request {
    case object Cede extends Request
    // ceded is false until the fiber has given the queue one turn
    final case class Compute(thunk: Value, ceded: Boolean) extends Request
    final case class Sleep(nanos: BigInteger, block: Long => Unit)
        extends Request
    final case class Start(prog: Value) extends Request
    final case class JoinEither(left: Fiber, right: Fiber) extends Request
    final case class WaitFiber(target: Fiber, cancel: Boolean) extends Request
    final case class RequestCancel(child: Fiber) extends Request
    final case class Scoped(
        acquire: Value,
        use: Value,
        settle: Value,
        finish: Value
    ) extends Request
  }

  private def request(req: Request): Value =
    SumValue(TagRequest, ProductValue.single(ExternalValue(req)))

  sealed private trait Frame derives CanEqual
  private object Frame {
    case object Done extends Frame
    final case class FlatMap(fn: Value, tail: Frame) extends Frame
    final case class Recover(fn: Value, tail: Frame) extends Frame
    // acquire is running under the mask
    final case class Acquire(
        use: Value,
        settle: Value,
        finish: Value,
        tail: Frame
    ) extends Frame
    // the body is running and owes one settlement of resource
    final case class Use(
        resource: Value,
        settle: Value,
        finish: Value,
        tail: Frame
    ) extends Frame
    // settle is running under the mask for a body that ended with outcome
    final case class Settle(outcome: Value, finish: Value, tail: Frame)
        extends Frame
    // a recover handler that a failure reached during cancellation
    final case class Handler(tail: Frame) extends Frame
  }

  private enum State derives CanEqual {
    case Reserved, Ready, Running, Parked, Finished
  }

  /** One registration of a parked fiber. A join links it to its targets.
    * Clearing `live` retires it, so a late wakeup cannot resume a later wait.
    */
  final private class Wait(val fiber: Fiber, val targets: List[Fiber]) {
    var live: Boolean = true
  }

  final private class Timer(
      val deadline: BigInt,
      val order: Long,
      val registration: Wait,
      val block: Long => Unit
  )

  final class Fiber private[ProgFibers] (
      private[ProgFibers] val id: Long,
      private[ProgFibers] var prog: Value,
      // The mandatory wait edge owner -> this, held while this is unfinished.
      private[ProgFibers] val owner: Option[Fiber]
  ) {
    private[ProgFibers] var stack: Frame = Frame.Done
    private[ProgFibers] var state: State = State.Reserved
    // Cancellation is deliverable only while mask is zero.
    private[ProgFibers] var mask: Int = 0
    private[ProgFibers] var cancelRequested: Boolean = false
    // Delivery has started: the fiber can now only end Canceled or Errored.
    private[ProgFibers] var canceling: Boolean = false
    private[ProgFibers] var outcome: Option[Value] = None
    private[ProgFibers] var sequence: Long = 0L
    private[ProgFibers] var children: List[Fiber] = Nil
    private[ProgFibers] var waiting: Option[Wait] = None
    private[ProgFibers] val waiters: mutable.ArrayBuffer[Wait] =
      mutable.ArrayBuffer.empty
    // One list of parked children for each acquisition in progress.
    private[ProgFibers] var reservations: List[List[Fiber]] = Nil
  }

  private def asFiber(v: Value): Fiber =
    v.asExternal.toAny match {
      case f: Fiber => f
      case other    =>
        // $COVERAGE-OFF$
        sys.error(s"expected fiber external value, found: $other")
      // $COVERAGE-ON$
    }

  val cede: Value = request(Request.Cede)

  def compute(thunk: Value): Value =
    request(Request.Compute(thunk, false))

  /** Only positive durations park. A host failure escapes the run like any
    * other runner fault. There is no typed error for sleep.
    */
  def sleep(nanos: BigInteger, block: Long => Unit): Value =
    if (nanos.signum <= 0) PureUnit
    else request(Request.Sleep(nanos, block))

  def start(prog: Value): Value =
    request(Request.Start(prog))

  // Owned is a single-field struct, so an Owned value is its Fiber.
  def joinEither(left: Value, right: Value): Value =
    request(Request.JoinEither(asFiber(left), asFiber(right)))

  def waitFiber(fiber: Value, mode: Value): Value =
    request(
      Request.WaitFiber(
        asFiber(fiber),
        mode.asSum.variant == WaitModeCancelAndWait
      )
    )

  def requestCancel(child: Value): Value =
    request(Request.RequestCancel(asFiber(child)))

  def scoped(acquire: Value, use: Value, settle: Value, finish: Value): Value =
    request(Request.Scoped(acquire, use, settle, finish))

  private def stepFix(arg: Value, fixfn: Value): Value = {
    lazy val fixed: Value =
      FnValue { case NonEmptyList(a, _) =>
        SumValue(TagApplyFix, ProductValue.fromList(a :: fixfn :: Nil))
      }

    callFn1(callFn1(fixfn, fixed), arg)
  }

  // $COVERAGE-OFF$ well-typed programs and the library cannot reach these
  private def violation(detail: String): Nothing =
    sys.error(s"Prog protocol violation: $detail")
  // $COVERAGE-ON$

  // Bound individual host waits to one day. The deadline itself is exact.
  private val MaxBlockNanos = BigInt(86400000000000L)

  /** A run could not release everything it owned. The message names the
    * teardown step that failed first and the cause is what the host threw. The
    * later failures of the same teardown are its suppressed exceptions.
    */
  final class TeardownFailed private[ProgFibers] (
      step: String,
      cause: Throwable
  ) extends RuntimeException(s"Prog teardown failed: $step", cause)

  /** A resource's entry in the registry of the run that owns it. The resource
    * keeps this, so whichever run attempts its release reaches the registry
    * that holds it.
    */
  sealed abstract class Ownership {

    /** A release of the resource was attempted, or its exit status was
      * collected: the run stops owning it. Repeating this changes nothing.
      */
    def end(): Unit
  }

  /** What an effect evaluated outside any run gets: no run could release the
    * resource, and a registry that outlives every run would keep it forever.
    * That resource is the caller's to release.
    */
  val unowned: Ownership = new Ownership {
    def end(): Unit = ()
  }

  final private class OwnedHandle(
      owned: Owned,
      val order: Long,
      val close: () => Unit
  ) extends Ownership {
    def end(): Unit = owned.disownHandle(order)
  }

  final private class OwnedChild(
      owned: Owned,
      val order: Long,
      val kill: () => Unit,
      val collect: () => Unit
  ) extends Ownership {
    def end(): Unit = owned.disownChild(order)
  }

  /** The handles and child processes one run owns. A host operation registers
    * the way to release what it acquired and ends the ownership when the
    * program closes or collects it. The registry never looks inside a resource.
    */
  final private class Owned {
    // Acquisition order across both maps, which is also the key.
    private var nextOrder: Long = 0L
    private val handles = mutable.LongMap.empty[OwnedHandle]
    private val children = mutable.LongMap.empty[OwnedChild]

    private def order(): Long = {
      val o = nextOrder
      nextOrder = o + 1L
      o
    }

    def handleCount: Int = handles.size
    def childCount: Int = children.size

    def ownHandle(close: () => Unit): Ownership = {
      val entry = new OwnedHandle(this, order(), close)
      handles.update(entry.order, entry)
      entry
    }

    def disownHandle(order: Long): Unit = {
      val _ = handles.remove(order)
    }

    def ownChild(kill: () => Unit, collect: () => Unit): Ownership = {
      val entry = new OwnedChild(this, order(), kill, collect)
      children.update(entry.order, entry)
      entry
    }

    def disownChild(order: Long): Unit = {
      val _ = children.remove(order)
    }

    /** Release everything still owned and return the failures in the order they
      * happened. One failure does not skip the other releases.
      */
    def teardown(): List[TeardownFailed] = {
      val failed = List.newBuilder[TeardownFailed]
      def attempt(step: String, release: () => Unit): Boolean =
        try {
          release()
          true
        } catch {
          case NonFatal(t) =>
            failed += new TeardownFailed(step, t)
            false
        }

      val spawned = mutable.ArrayBuffer.from(children.valuesIterator)
      children.clear()
      // Signal every child before waiting for any, so one slow exit does
      // not leave the later children running. A child that could not be
      // killed is not waited for: nothing bounds that wait.
      val killed = spawned
        .sortInPlaceBy(_.order)
        .filter(c => attempt("killing an owned child", c.kill))
      killed.foreach(c => attempt("collecting an owned child", c.collect))

      // The children are gone, so nothing still uses a handle one of them
      // borrowed.
      val open = mutable.ArrayBuffer.from(handles.valuesIterator)
      handles.clear()
      open
        .sortInPlaceBy(h => -h.order)
        .foreach(h => attempt("closing an owned handle", h.close))

      failed.result()
    }
  }

  // The registry of the run on this thread. A run sets it for its
  // duration and puts back what it found, so a run started from inside an
  // effect has its own registry and the outer one is intact when it ends.
  private val currentOwned: ThreadLocal[Option[Owned]] =
    new ThreadLocal[Option[Owned]] {
      override def initialValue(): Option[Owned] = None
    }

  /** The run on this thread now owns a handle. If the program has not closed it
    * when the run ends, the run calls `close`, which throws if the host close
    * fails. The handle keeps the result and ends it when a close is attempted,
    * whether or not that close succeeds.
    */
  def ownHandle(close: () => Unit): Ownership =
    currentOwned.get().fold(unowned)(_.ownHandle(close))

  /** The run on this thread now owns a child. If the program has not collected
    * its exit status when the run ends, the run calls `kill` and then
    * `collect`, which returns once the child is gone. Each throws if the host
    * operation fails. The child keeps the result and ends it when its exit
    * status has been collected.
    */
  def ownChild(kill: () => Unit, collect: () => Unit): Ownership =
    currentOwned.get().fold(unowned)(_.ownChild(kill, collect))

  /** How many handles the run on this thread owns: zero outside a run. */
  def ownedHandles: Int = currentOwned.get().fold(0)(_.handleCount)

  /** How many children the run on this thread owns: zero outside a run. */
  def ownedChildren: Int = currentOwned.get().fold(0)(_.childCount)

  // Bound each turn so timers and other fibers get service. Discarded
  // frames count as work too.
  private val TurnSteps = 1024

  final private class Run(main: Value) {
    private val root: Fiber = new Fiber(0L, main, None)
    private val ready: mutable.ArrayDeque[Fiber] = mutable.ArrayDeque.empty
    private val timers: mutable.PriorityQueue[Timer] =
      mutable.PriorityQueue.empty(using
        Ordering.by[Timer, (BigInt, Long)](t => (t.deadline, t.order)).reverse
      )
    private var lastTick = System.nanoTime()
    private var elapsedNanos = BigInt(0)
    private var nextId: Long = 1L
    // Publication and timer order. A Long cannot wrap in the life of a run.
    private var nextSequence: Long = 1L

    // Accumulate differences so a deadline can span a nanoTime wrap.
    private def elapsed(): BigInt = {
      val now = System.nanoTime()
      elapsedNanos += now - lastTick
      lastTick = now
      elapsedNanos
    }

    private def sequence(): Long = {
      val s = nextSequence
      nextSequence = s + 1L
      s
    }

    private def makeReady(f: Fiber): Unit = {
      f.state = State.Ready
      ready.append(f)
    }

    private def deliverable(f: Fiber): Boolean =
      f.cancelRequested && (f.mask == 0) && !f.canceling

    // Start unwinding. A failure already in flight keeps its typed path
    // through the handlers: it takes precedence over cancellation.
    private def deliver(f: Fiber): Unit = {
      f.canceling = true
      if (f.prog.asSum.variant != TagRaise) f.prog = CancelProg
    }

    private def park(f: Fiber, wait: Wait): Unit = {
      f.waiting = Some(wait)
      f.state = State.Parked
      wait.targets.foreach(_.waiters.append(wait))
    }

    // Retire a registration on every target. A timer finds it dead later.
    private def retire(wait: Wait): Unit = {
      wait.live = false
      wait.targets.foreach(_.waiters.filterInPlace(_ ne wait))
      wait.fiber.waiting = None
    }

    private def publish(f: Fiber, outcome: Value): Unit = {
      f.outcome = Some(outcome)
      f.sequence = sequence()
      f.state = State.Finished
      f.prog = PureUnit
      f.stack = Frame.Done
      f.owner.foreach(o => o.children = o.children.filterNot(_ eq f))
      // Detach the waiter list. Each waiter resumes its request and
      // compares publication numbers then (ProgPair ValidWait).
      val woken = f.waiters.toList
      f.waiters.clear()
      woken.foreach { wait =>
        if (wait.live) {
          retire(wait)
          makeReady(wait.fiber)
        }
      }
    }

    // The idempotent signal shared by request_cancel and cancel.
    private def requestCancel(target: Fiber): Unit =
      if (target.outcome.isEmpty) {
        target.cancelRequested = true
        if (deliverable(target))
          target.waiting.foreach { wait =>
            // Detach only this waiter. Its next turn starts unwinding.
            retire(wait)
            makeReady(target)
          }
      }

    // Adding waiter -> target closes a cycle exactly when target already
    // reaches waiter, including a path of length zero (ProgJoins CheckWait).
    private def reaches(target: Fiber, waiter: Fiber): Boolean = {
      val seen = mutable.HashSet.empty[Long]
      var todo: List[Fiber] = target :: Nil
      var found = false
      while (!found && todo.nonEmpty) {
        val next = todo.head
        todo = todo.tail
        if (next eq waiter) found = true
        else if (next.outcome.isEmpty && seen.add(next.id)) {
          todo = next.children reverse_::: todo
          next.waiting.foreach(w => todo = w.targets reverse_::: todo)
        }
      }
      found
    }

    private def startSettle(
        f: Fiber,
        body: Value,
        resource: Value,
        settle: Value,
        finish: Value,
        tail: Frame
    ): Unit = {
      f.mask += 1
      f.stack = Frame.Settle(body, finish, tail)
      f.prog = callFn1(settle, resource)
    }

    // Decide between delivery and cancellation and apply finish in one
    // transition (ProgScope Handoff).
    private def handoff(
        f: Fiber,
        body: Value,
        settled: Value,
        finish: Value
    ): Unit = {
      if (deliverable(f)) f.canceling = true
      val unwinding = f.canceling && (f.mask == 0)
      val seen =
        if (unwinding && (body.asSum.variant == OutcomeSucceeded)) Canceled
        else body
      val out = callFn2(finish, seen, settled).asSum
      if (out.variant == OutcomeErrored) f.prog = raise(out.value.get(0))
      else if ((out.variant == OutcomeSucceeded) && !unwinding)
        f.prog = pure(out.value.get(0))
      else {
        // Cancellation at this scope. Once unwinding has started a
        // success cannot be delivered.
        f.cancelRequested = true
        f.canceling = true
        f.prog = CancelProg
      }
    }

    private def commit(f: Fiber): Unit =
      f.reservations match {
        case head :: rest =>
          f.reservations = rest
          head.reverseIterator.foreach(makeReady)
        // $COVERAGE-OFF$
        case Nil => violation("no acquisition to commit")
        // $COVERAGE-ON$
      }

    // No child code has run and no child outcome is owed.
    private def discard(f: Fiber): Unit =
      f.reservations match {
        case head :: rest =>
          f.reservations = rest
          head.reverseIterator.foreach(publish(_, Canceled))
        // $COVERAGE-OFF$
        case Nil => violation("no acquisition to discard")
        // $COVERAGE-ON$
      }

    private def succeed(f: Fiber, value: Value): Unit =
      f.stack match {
        case Frame.Done              => publish(f, succeeded(value))
        case Frame.FlatMap(fn, tail) =>
          f.stack = tail
          f.prog = callFn1(fn, value)
        case Frame.Recover(_, tail)                   => f.stack = tail
        case Frame.Acquire(use, settle, finish, tail) =>
          // Install the settlement frame and commit the reserved children
          // before unmasking, even if a request is pending.
          commit(f)
          f.stack = Frame.Use(value, settle, finish, tail)
          f.mask -= 1
          // A request that is now deliverable skips the body.
          if (deliverable(f)) deliver(f)
          else f.prog = callFn1(use, value)
        case Frame.Use(resource, settle, finish, tail) =>
          startSettle(f, succeeded(value), resource, settle, finish, tail)
        case Frame.Settle(body, finish, tail) =>
          f.stack = tail
          f.mask -= 1
          handoff(f, body, value, finish)
        case Frame.Handler(tail) =>
          // The handler recovered. Resume cancellation and skip the
          // success continuations outside it.
          f.stack = tail
          f.mask -= 1
          f.prog = CancelProg
      }

    private def fail(f: Fiber, err: Value): Unit =
      f.stack match {
        case Frame.Done              => publish(f, errored(err))
        case Frame.FlatMap(_, tail)  => f.stack = tail
        case Frame.Recover(fn, tail) =>
          if (f.canceling && (f.mask == 0)) {
            // A real failure crossed a handler during cancellation.
            // Run it masked, including its binds and finalizers.
            f.mask += 1
            f.stack = Frame.Handler(tail)
          } else f.stack = tail
          f.prog = callFn1(fn, err)
        case Frame.Acquire(_, _, _, tail) =>
          // A failed acquisition owes no release.
          discard(f)
          f.stack = tail
          f.mask -= 1
          // A request that waited out the acquisition is deliverable
          // here with the failure in flight. The failure keeps its path,
          // so the handlers it crosses run masked.
          if (deliverable(f)) deliver(f)
        case Frame.Use(resource, settle, finish, tail) =>
          startSettle(f, errored(err), resource, settle, finish, tail)
        case Frame.Handler(tail) =>
          f.stack = tail
          f.mask -= 1
        // $COVERAGE-OFF$ settle has type forall f. Prog[f, y]
        case Frame.Settle(_, _, _) => violation("settle raised an error")
        // $COVERAGE-ON$
      }

    private def unwind(f: Fiber): Unit =
      f.stack match {
        case Frame.Done                                => publish(f, Canceled)
        case Frame.FlatMap(_, tail)                    => f.stack = tail
        case Frame.Recover(_, tail)                    => f.stack = tail
        case Frame.Use(resource, settle, finish, tail) =>
          startSettle(f, Canceled, resource, settle, finish, tail)
        // $COVERAGE-OFF$ only a finish that cancels inside a masked region
        // can unwind through these frames, and the library has none
        case Frame.Handler(tail) =>
          f.stack = tail
          f.mask -= 1
        case Frame.Acquire(_, _, _, tail) =>
          discard(f)
          f.stack = tail
          f.mask -= 1
        case Frame.Settle(_, _, _) => violation("settle was canceled")
        // $COVERAGE-ON$
      }

    private def perform(f: Fiber, req: Request): Unit =
      req match {
        case Request.Cede =>
          f.prog = PureUnit
          makeReady(f)
        case Request.Compute(thunk, ceded) =>
          if (ceded) f.prog = pure(callFn1(thunk, UnitValue))
          else {
            // There are no compute workers on this backend. Give other
            // fibers a turn, then evaluate here. A cancellation delivered
            // in between removes the job before it runs.
            f.prog = request(Request.Compute(thunk, true))
            makeReady(f)
          }
        case Request.Sleep(nanos, block) =>
          val deadline = elapsed() + BigInt(nanos)
          val wait = new Wait(f, Nil)
          park(f, wait)
          timers.enqueue(new Timer(deadline, sequence(), wait, block))
        case Request.Start(prog) =>
          f.reservations match {
            case head :: rest =>
              val child = new Fiber(nextId, prog, Some(f))
              nextId += 1L
              f.children = child :: f.children
              f.reservations = (child :: head) :: rest
              f.prog = pure(ExternalValue(child))
            // $COVERAGE-OFF$ start is private to scoped acquisitions
            case Nil => violation("start outside an acquisition")
            // $COVERAGE-ON$
          }
        case Request.JoinEither(left, right) =>
          // Inspect both outcomes and register the wait in one
          // transition. The earlier publication wins. When the fiber is
          // woken it runs this request again.
          (left.outcome, right.outcome) match {
            case (Some(l), Some(_))
                if (left eq right) || (left.sequence < right.sequence) =>
              f.prog = pure(leftFirst(l))
            case (_, Some(r))    => f.prog = pure(rightFirst(r))
            case (Some(l), None) => f.prog = pure(leftFirst(l))
            case (None, None)    =>
              park(
                f,
                new Wait(
                  f,
                  if (left eq right) left :: Nil else left :: right :: Nil
                )
              )
          }
        case Request.WaitFiber(target, cancel) =>
          target.outcome match {
            case Some(out) => f.prog = pure(out)
            case None      =>
              // Validate the edge, register the waiter and signal in one
              // transition. A rejected wait changes nothing.
              if (reaches(target, f)) f.prog = raise(CyclicJoin)
              else {
                if (cancel) requestCancel(target)
                park(f, new Wait(f, target :: Nil))
              }
          }
        case Request.RequestCancel(child) =>
          requestCancel(child)
          f.prog = PureUnit
        case Request.Scoped(acquire, use, settle, finish) =>
          f.mask += 1
          f.reservations = Nil :: f.reservations
          f.stack = Frame.Acquire(use, settle, finish, f.stack)
          f.prog = acquire
      }

    private def step(f: Fiber): Unit = {
      val sum = f.prog.asSum
      sum.variant match {
        case TagFlatMap =>
          f.stack = Frame.FlatMap(sum.value.get(1), f.stack)
          f.prog = sum.value.get(0)
        case TagPure    => succeed(f, sum.value.get(0))
        case TagRaise   => fail(f, sum.value.get(0))
        case TagRecover =>
          f.stack = Frame.Recover(sum.value.get(1), f.stack)
          f.prog = sum.value.get(0)
        case TagApplyFix =>
          f.prog = stepFix(sum.value.get(0), sum.value.get(1))
        case TagEffect =>
          // Check before starting an effect.
          if (deliverable(f)) deliver(f)
          else f.prog = callFn1(sum.value.get(1), sum.value.get(0))
        case TagRequest =>
          if (deliverable(f)) deliver(f)
          else
            sum.value.get(0).asExternal.toAny match {
              case req: Request => perform(f, req)
              // $COVERAGE-OFF$
              case other => violation(s"invalid request: $other")
              // $COVERAGE-ON$
            }
        case TagCancel => unwind(f)
        // $COVERAGE-OFF$
        case other => sys.error(s"invalid Prog tag: $other")
        // $COVERAGE-ON$
      }
    }

    private def turn(f: Fiber): Unit = {
      f.state = State.Running
      // Check on resumption and at each scheduling boundary.
      if (deliverable(f)) deliver(f)
      var steps = 0
      while ((steps < TurnSteps) && (f.state == State.Running)) {
        step(f)
        steps += 1
      }
      if (f.state == State.Running) makeReady(f)
    }

    private def fire(timer: Timer): Unit = {
      val f = timer.registration.fiber
      retire(timer.registration)
      f.prog = PureUnit
      makeReady(f)
    }

    // Deliver every timer that is due, so a busy fiber cannot starve one.
    private def fireDue(): Unit =
      while (
        timers.nonEmpty && (!timers.head.registration.live || (timers.head.deadline <= elapsed()))
      ) {
        val timer = timers.dequeue()
        if (timer.registration.live) fire(timer)
      }

    def run(): Either[Value, Value] = {
      makeReady(root)
      while (root.outcome.isEmpty) {
        fireDue()
        if (ready.nonEmpty) turn(ready.removeHead())
        else if (timers.nonEmpty) {
          // A host wait can return early. Only fireDue removes a timer.
          val timer = timers.head
          val remaining = timer.deadline - elapsed()
          if (remaining.signum > 0)
            timer.block(remaining.min(MaxBlockNanos).longValue)
        }
        // $COVERAGE-OFF$ joins are acyclic and every other wait is a timer
        else violation("no fiber can make progress")
        // $COVERAGE-ON$
      }

      root.outcome match {
        case Some(done) =>
          val out = done.asSum
          if (out.variant == OutcomeSucceeded) Right(out.value.get(0))
          else if (out.variant == OutcomeErrored) Left(out.value.get(0))
          // $COVERAGE-OFF$ nothing holds the root's fiber to cancel it
          else violation("the root fiber was canceled")
        case None => violation("the root has no outcome")
        // $COVERAGE-ON$
      }
    }
  }

  /** Run a Prog to its result on a fresh scheduler: Left is the program's typed
    * error.
    *
    * Before returning, the run kills and collects the children it still owns,
    * in spawn order, and then closes the handles it still owns, newest first.
    * If any of that fails the run throws [[TeardownFailed]] for the first
    * failure even though the program has a result. A run that leaves with an
    * exception tears down as well and keeps that exception: the teardown
    * failures are added to it as suppressed exceptions.
    */
  def run(prog: Value): Either[Value, Value] = {
    val owned = new Owned
    val outer = currentOwned.get()
    currentOwned.set(Some(owned))
    try {
      val result =
        try new Run(prog).run()
        catch {
          case leaving: Throwable =>
            owned.teardown().foreach(leaving.addSuppressed)
            throw leaving
        }
      // Every host effect runs to completion on this thread inside one
      // scheduler step. None is in flight now that the root has its
      // outcome, so nothing can add to the registry during the teardown.
      owned.teardown() match {
        case Nil            => result
        case first :: later =>
          later.foreach(first.addSuppressed)
          throw first
      }
    } finally currentOwned.set(outer)
  }
}
