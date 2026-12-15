package dev.bosatsu

import cats.data.NonEmptyList
import dev.bosatsu.Value.{FnValue, SumValue, UnitValue, VInt}

/** Paths of the scheduler that the library in Bosatsu/Prog/Concurrent
  * cannot reach: its own acquisitions never fail after a start. These
  * programs are built by hand from the private operations.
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
      case Right(Value.Tuple(VInt(err) :: VInt(variant) :: Nil)) =>
        assertEquals(err.intValue, 7)
        assertEquals(variant.intValue, canceledVariant)
      case other => fail(s"unexpected result: $other")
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
          case other => fail(s"expected two reserved children: $other")
        }
      }
    )

    ProgFibers.run(prog) match {
      // enum First: LeftFirst, RightFirst
      case Right(VInt(variant)) => assertEquals(variant.intValue, 0)
      case other                => fail(s"unexpected result: $other")
    }
  }
}
