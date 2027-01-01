package dev.bosatsu

import cats.data.NonEmptyList
import scala.annotation.unused

sealed abstract class FfiCall(val arity: Int) {
  def value: Value
  // Preserve the typed evaluator API. A Matchless host has only the arity.
  final def call(@unused t: rankn.Type): Value = value
}

object FfiCall {
  final case class Const(value: Value) extends FfiCall(0)

  final case class Fn1(fn: Value => Value) extends FfiCall(1) {
    val value: Value = Value.FnValue.fn1(fn)
  }
  final case class Fn2(fn: (Value, Value) => Value) extends FfiCall(2) {
    val value: Value = Value.FnValue.fn2(fn)
  }
  final case class Fn3(fn: (Value, Value, Value) => Value) extends FfiCall(3) {
    val value: Value = Value.FnValue.fn3(fn)
  }

  final case class Fn4(fn: (Value, Value, Value, Value) => Value)
      extends FfiCall(4) {
    import Value.FnValue

    val value: FnValue =
      FnValue {
        case NonEmptyList(e1, e2 :: e3 :: e4 :: _) => fn(e1, e2, e3, e4)
        case args => FnValue.wrongArity(4, args.length)
      }
  }

  final case class Fn5(fn: (Value, Value, Value, Value, Value) => Value)
      extends FfiCall(5) {
    import Value.FnValue

    val value: FnValue =
      FnValue {
        case NonEmptyList(e1, e2 :: e3 :: e4 :: e5 :: _) =>
          fn(e1, e2, e3, e4, e5)
        case args => FnValue.wrongArity(5, args.length)
      }
  }
}
