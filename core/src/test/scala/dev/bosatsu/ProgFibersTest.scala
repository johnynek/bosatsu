package dev.bosatsu

import cats.data.NonEmptyList
import cats.syntax.show.*
import dev.bosatsu.Value.{FnValue, ProductValue, SumValue, UnitValue, VInt}
import EqCompare.given
import java.math.BigInteger

/** Paths of the scheduler that the library in Bosatsu/Prog/Concurrent cannot
  * reach: its own acquisitions never fail after a start. These programs are
  * built by hand from the private operations.
  *
  * The registry tests own stand-ins instead of host resources, so they fix the
  * order and the failure rules of a teardown on every platform.
  */
class ProgFibersTest extends munit.FunSuite {
  private def fn1(f: Value => Value): Value =
    FnValue { case NonEmptyList(a, _) => f(a) }

  private def fn2(f: (Value, Value) => Value): Value =
    FnValue { args =>
      args.tail match {
        case b :: _ => f(args.head, b)
        case Nil    => fail("expected two arguments")
      }
    }

  private val unit: Value = PredefImpl.prog_pure(UnitValue)
  // enum WaitMode: Observe, CancelAndWait
  private val observe: Value = SumValue(0, UnitValue)
  // enum Outcome: Canceled, Errored(error), Succeeded(value)
  private val canceledVariant = 0

  test("a failed acquisition discards its reserved child, which runs no code") {
    var ran = false
    var reserved: Option[Value] = None
    val child = PredefImpl.prog_effect(
      UnitValue,
      _ => {
        ran = true
        unit
      }
    )
    // Reserve the child, then fail before the scope can commit it.
    val acquire = PredefImpl.prog_flat_map(
      ProgFibers.start(child),
      fn1 { owned =>
        reserved = Some(owned)
        PredefImpl.prog_raise_error(VInt(7))
      }
    )
    val scope = ProgFibers.scoped(
      acquire,
      fn1(_ => fail("the body of a failed acquisition ran")),
      fn1(_ => fail("a failed acquisition owes no settlement")),
      fn2((body, _) => body)
    )
    // The child must already be published: this wait would otherwise park
    // the root with nothing left to wake it.
    val prog = PredefImpl.prog_recover(
      scope,
      fn1 { err =>
        reserved match {
          case Some(owned) =>
            PredefImpl.prog_flat_map(
              ProgFibers.waitFiber(owned, observe),
              fn1(out =>
                PredefImpl.prog_pure(
                  Value.Tuple(err, VInt(out.asSum.variant))
                )
              )
            )
          case None => fail("the acquisition never reserved its child")
        }
      }
    )

    ProgFibers.run(prog) match {
      case Right(Value.Tuple(VInt(err), VInt(variant))) =>
        assertEquals(err.intValue, 7)
        assertEquals(variant.intValue, canceledVariant)
      case other => fail(s"unexpected result: ${other.show}")
    }
    assert(!ran, "the discarded child ran")
  }

  test("discarded children are published in the order they were reserved") {
    var reserved: List[Value] = Nil
    val reserve = fn1 { owned =>
      reserved = owned :: reserved
      unit
    }
    val acquire = PredefImpl.prog_flat_map(
      PredefImpl.prog_flat_map(ProgFibers.start(unit), reserve),
      fn1 { _ =>
        PredefImpl.prog_flat_map(
          PredefImpl.prog_flat_map(ProgFibers.start(unit), reserve),
          fn1(_ => PredefImpl.prog_raise_error(VInt(7)))
        )
      }
    )
    val scope = ProgFibers.scoped(
      acquire,
      fn1(_ => fail("the body of a failed acquisition ran")),
      fn1(_ => fail("a failed acquisition owes no settlement")),
      fn2((body, _) => body)
    )
    // Both children are published by now, so the earlier one wins.
    val prog = PredefImpl.prog_recover(
      scope,
      fn1 { _ =>
        reserved match {
          case second :: first :: Nil =>
            PredefImpl.prog_flat_map(
              ProgFibers.joinEither(first, second),
              fn1(which => PredefImpl.prog_pure(VInt(which.asSum.variant)))
            )
          case other => fail(s"expected two reserved children: ${other.show}")
        }
      }
    )

    ProgFibers.run(prog) match {
      // enum First: LeftFirst, RightFirst
      case Right(VInt(variant)) => assertEquals(variant.intValue, 0)
      case other                => fail(s"unexpected result: ${other.show}")
    }
  }

  private def effect(body: => Value): Value =
    PredefImpl.prog_effect(UnitValue, _ => body)

  // Run the steps in order for their effects.
  private def steps(first: Value, rest: Value*): Value =
    rest.foldLeft(first)((acc, next) =>
      PredefImpl.prog_flat_map(acc, fn1(_ => next))
    )

  /** Records the releases a teardown performs, and fails the named ones. */
  final private class Releases(failing: Set[String]) {
    private var log: List[String] = Nil
    def seen: List[String] = log.reverse

    private def release(step: String): Unit = {
      log = step :: log
      if (failing(step)) throw new IllegalStateException(step)
    }

    def handle(name: String): ProgFibers.Ownership =
      ProgFibers.ownHandle(() => release(s"close $name"))

    def child(name: String): ProgFibers.Ownership =
      ProgFibers.ownChild(
        () => release(s"kill $name"),
        () => release(s"collect $name")
      )
  }

  test(
    "a run stops its children in spawn order, then closes its handles newest first"
  ) {
    val releases = new Releases(Set.empty)
    val prog = effect {
      val _ = releases.handle("h1")
      val _ = releases.child("c1")
      val _ = releases.handle("h2")
      val _ = releases.child("c2")
      assertEquals(ProgFibers.ownedHandles, 2)
      assertEquals(ProgFibers.ownedChildren, 2)
      // Nothing is released while the program still runs.
      assertEquals(releases.seen, Nil)
      PredefImpl.prog_pure(VInt(1))
    }

    assertEquals(ProgFibers.run(prog), Right(VInt(1)))
    assertEquals(
      releases.seen,
      List(
        "kill c1",
        "kill c2",
        "collect c1",
        "collect c2",
        "close h2",
        "close h1"
      )
    )
  }

  test("a run does not release what the program closed or collected") {
    val releases = new Releases(Set.empty)
    val prog = effect {
      val h = releases.handle("h")
      val c = releases.child("c")
      val kept = releases.handle("kept")
      h.end()
      assertEquals(ProgFibers.ownedHandles, 1)
      assertEquals(ProgFibers.ownedChildren, 1)
      c.end()
      assertEquals(ProgFibers.ownedChildren, 0)
      // Ending twice, or something never owned, changes nothing.
      h.end()
      c.end()
      ProgFibers.unowned.end()
      assertEquals(ProgFibers.ownedHandles, 1)
      // A run started inside an effect ends this run's ownership too: the
      // entry belongs to the run that registered it.
      assertEquals(
        ProgFibers.run(effect { kept.end(); unit }),
        Right(UnitValue)
      )
      assertEquals(ProgFibers.ownedHandles, 0)
      unit
    }

    assertEquals(ProgFibers.run(prog), Right(UnitValue))
    assertEquals(releases.seen, Nil)
  }

  test("a run releases what it owns when the program fails") {
    val releases = new Releases(Set.empty)
    val prog = effect {
      val _ = releases.handle("h")
      PredefImpl.prog_raise_error(VInt(7))
    }

    assertEquals(ProgFibers.run(prog), Left(VInt(7)))
    assertEquals(releases.seen, List("close h"))
  }

  test(
    "a teardown failure fails a run that succeeded and skips no other release"
  ) {
    val releases = new Releases(Set("kill c1", "collect c2", "close h2"))
    val prog = effect {
      val _ = releases.handle("h1")
      val _ = releases.child("c1")
      val _ = releases.child("c2")
      val _ = releases.child("c3")
      val _ = releases.handle("h2")
      val _ = releases.handle("h3")
      PredefImpl.prog_pure(VInt(1))
    }

    val failed = intercept[ProgFibers.TeardownFailed](ProgFibers.run(prog))
    // A child that could not be killed is not waited for. Everything else
    // is attempted once.
    assertEquals(
      releases.seen,
      List(
        "kill c1",
        "kill c2",
        "kill c3",
        "collect c2",
        "collect c3",
        "close h3",
        "close h2",
        "close h1"
      )
    )
    // The first failure is reported and it carries the later ones.
    assertEquals(
      failed.getMessage,
      "Prog teardown failed: killing an owned child"
    )
    assertEquals(Option(failed.getCause).map(_.getMessage), Some("kill c1"))
    assertEquals(
      failed.getSuppressed.toList.map(t =>
        (t.getMessage, Option(t.getCause).map(_.getMessage))
      ),
      List(
        ("Prog teardown failed: collecting an owned child", Some("collect c2")),
        ("Prog teardown failed: closing an owned handle", Some("close h2"))
      )
    )
  }

  test(
    "a run that leaves with an exception tears down and keeps that exception"
  ) {
    val releases = new Releases(Set("close h1"))
    val prog = steps(
      effect {
        val _ = releases.handle("h1")
        val _ = releases.child("c1")
        val _ = releases.handle("h2")
        unit
      },
      effect(throw new IllegalArgumentException("boom"))
    )

    val thrown = intercept[IllegalArgumentException](ProgFibers.run(prog))
    assertEquals(thrown.getMessage, "boom")
    assertEquals(
      releases.seen,
      List("kill c1", "collect c1", "close h2", "close h1")
    )
    assertEquals(
      thrown.getSuppressed.toList.map(_.getMessage),
      List("Prog teardown failed: closing an owned handle")
    )
    // The run is over on this thread, whichever way it left.
    assertEquals(ProgFibers.ownedHandles, 0)
  }

  test(
    "each run has its own registry, including a run started inside an effect"
  ) {
    val releases = new Releases(Set.empty)
    val inner = effect {
      val _ = releases.handle("inner")
      assertEquals(ProgFibers.ownedHandles, 1)
      unit
    }
    val outer = steps(
      effect {
        val _ = releases.handle("outer")
        unit
      },
      effect {
        assertEquals(ProgFibers.run(inner), Right(UnitValue))
        // The inner run released its own handle and left this run's alone.
        assertEquals(releases.seen, List("close inner"))
        assertEquals(ProgFibers.ownedHandles, 1)
        unit
      }
    )

    assertEquals(ProgFibers.run(outer), Right(UnitValue))
    assertEquals(releases.seen, List("close inner", "close outer"))

    // A later run starts with nothing and releases nothing of the earlier ones.
    val later = effect {
      assertEquals(ProgFibers.ownedHandles, 0)
      assertEquals(ProgFibers.ownedChildren, 0)
      unit
    }
    assertEquals(ProgFibers.run(later), Right(UnitValue))
    assertEquals(releases.seen, List("close inner", "close outer"))
  }

  test("an inner run that throws leaves the outer registry in place") {
    val releases = new Releases(Set.empty)
    val outer = steps(
      effect {
        val _ = releases.handle("outer")
        unit
      },
      effect {
        val _ = intercept[IllegalArgumentException](
          ProgFibers.run(effect(throw new IllegalArgumentException("inner")))
        )
        assertEquals(ProgFibers.ownedHandles, 1)
        assertEquals(releases.seen, Nil)
        unit
      }
    )

    assertEquals(ProgFibers.run(outer), Right(UnitValue))
    assertEquals(releases.seen, List("close outer"))
  }

  test("outside a run nothing is owned and nothing is released") {
    val releases = new Releases(Set.empty)
    val h = releases.handle("h")
    val c = releases.child("c")
    assertEquals(ProgFibers.ownedHandles, 0)
    assertEquals(ProgFibers.ownedChildren, 0)
    h.end()
    c.end()
    assertEquals(ProgFibers.run(unit), Right(UnitValue))
    assertEquals(releases.seen, Nil)
  }

  test("nonpositive sleeps are pure at construction") {
    assertEquals(PredefImpl.prog_core_sleep(VInt(0)), unit)
    assertEquals(PredefImpl.prog_core_sleep(VInt(-1)), unit)
  }

  test(
    "a long sleep retries short host waits and a host fault escapes the run"
  ) {
    var calls = 0
    val sleep = ProgFibers.sleep(
      BigInteger.ONE.shiftLeft(128),
      nanos => {
        assert(nanos > 0L && nanos < Long.MaxValue)
        calls += 1
        if (calls == 2) throw new IllegalStateException("timer fault")
      }
    )
    val err = intercept[IllegalStateException](ProgFibers.run(sleep))
    assertEquals(err.getMessage, "timer fault")
    assertEquals(calls, 2)
  }

  test("a fiber that is canceled leaves what it acquired to the run") {
    val releases = new Releases(Set.empty)
    // The child acquires and then parks. Its scope cancels it there, so no
    // code of the program ever receives the handle.
    val child = PredefImpl.prog_flat_map(
      effect {
        val _ = releases.handle("h")
        unit
      },
      fn1(_ =>
        ProgFibers.sleep(
          BigInteger.valueOf(Long.MaxValue),
          _ => fail("blocked")
        )
      )
    )
    // enum WaitMode: Observe, CancelAndWait
    val cancelAndWait: Value = SumValue(1, UnitValue)
    val scope = ProgFibers.scoped(
      ProgFibers.start(child),
      fn1(_ => ProgFibers.cede),
      fn1(owned => ProgFibers.waitFiber(owned, cancelAndWait)),
      fn2((_, settled) => SumValue(2, ProductValue.single(settled)))
    )
    val prog = PredefImpl.prog_flat_map(
      scope,
      fn1 { out =>
        assertEquals(out.asSum.variant, canceledVariant)
        assertEquals(ProgFibers.ownedHandles, 1)
        assertEquals(releases.seen, Nil)
        unit
      }
    )

    assertEquals(ProgFibers.run(prog), Right(UnitValue))
    assertEquals(releases.seen, List("close h"))
  }
}
