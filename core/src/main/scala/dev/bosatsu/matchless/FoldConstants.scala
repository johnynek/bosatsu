package dev.bosatsu.matchless

import cats.data.NonEmptyList
import dev.bosatsu.{
  Int64Intrinsics,
  Lit,
  PackageName,
  PredefImpl,
  PredefName,
  PredefNames
}
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.Int64Intrinsics.{Intrinsic, LiteralConversion}
import java.math.BigInteger

/** Inline the operand lookups at their point of use. This dispatches on
  * the primitive before resolving any bindings, without capturing a thunk
  * for each argument of every global call.
  */
private[matchless] object FoldConstants {
  private val charToInt = PredefName.value("char_to_Int")
  private val shiftLeft = PredefName.value("shift_left_Int")
  private val mod = PredefName.value("mod_Int")
  private val divMod = PredefName.value("div_mod")

  // Bound both compiler work and the size of constants propagated to
  // callers. Repeated squaring can grow exponentially even without shifts.
  private val MaxIntBits = 4096
  // Check the magnitude before shifting. Negative counts reverse direction.
  private val MaxShiftBits = 10 // |count| <= 1023

  def global[A](g: Global[A]): StaticAtom[A] =
    g match {
      case Global(_, Int64Intrinsics.packageName, Intrinsic.MinValue.name) =>
        Literal(Lit.Int64(Long.MinValue))
      case Global(_, Int64Intrinsics.packageName, Intrinsic.MaxValue.name) =>
        Literal(Lit.Int64(Long.MaxValue))
      case _ => g
    }

  inline def unary[A](
      pack: PackageName,
      name: Bindable,
      inline arg: Expr[A],
      phase: CleanupPhase
  ): Option[Expr[Nothing]] =
    if (
      phase == CleanupPhase.AfterGlobalInlining &&
      pack == PackageName.PredefName && name == charToInt
    )
      arg match {
        case Literal(c: Lit.Chr) => Some(Literal(Lit.fromInt(c.toCodePoint)))
        case _                   => None
      }
    else if (
      phase == CleanupPhase.AfterGlobalInlining &&
      pack == Int64Intrinsics.packageName && name == Intrinsic.Int64ToInt.name
    )
      arg match {
        case Literal(Lit.Int64(value)) => Some(Literal(Lit(value)))
        case _                         => None
      }
    else
      // These two conversions also fold during ordinary local cleanup.
      Int64Intrinsics.literalConversion(pack, name) match {
        case Some(convert) =>
          arg match {
            case Literal(Lit.Integer(value)) =>
              Some(convert(value) match {
                case LiteralConversion.Value(bits) => Literal(Lit.Int64(bits))
                case LiteralConversion.SomeValue(bits) =>
                  OptionExpr.some(Literal(Lit.Int64(bits)))
                case LiteralConversion.NoValue => OptionExpr.None
              })
            case _ => None
          }
        case None => None
      }

  private def bounded(value: BigInteger): Option[Expr[Nothing]] =
    Option.when(value.bitLength <= MaxIntBits)(Literal(Lit(value)))

  private type IntOp = (BigInteger, BigInteger) => Option[Expr[Nothing]]

  private val intOps = Map[Bindable, IntOp](
    PredefNames.add -> ((a, b) => bounded(a.add(b))),
    PredefNames.sub -> ((a, b) => bounded(a.subtract(b))),
    PredefNames.mul -> ((a, b) => bounded(a.multiply(b))),
    PredefNames.div -> ((a, b) => bounded(PredefImpl.divBigInteger(a, b))),
    mod -> ((a, b) => bounded(PredefImpl.modBigInteger(a, b))),
    divMod -> { (a, b) =>
      val (q, r) = PredefImpl.divModBigInteger(a, b)
      Option.when(q.bitLength <= MaxIntBits && r.bitLength <= MaxIntBits) {
        App(MakeStruct(2), NonEmptyList.of(Literal(Lit(q)), Literal(Lit(r))))
      }
    },
    shiftLeft -> { (a, b) =>
      if (b.abs.bitLength > MaxShiftBits) None
      else bounded(PredefImpl.shiftLeft(a, b))
    },
    PredefNames.shift_right_Int -> { (a, b) =>
      if (b.abs.bitLength > MaxShiftBits) None
      else bounded(PredefImpl.shiftRight(a, b))
    }
  )

  // Long arithmetic wraps. The shared helpers implement floor division,
  // division by zero and shifts outside the machine range (including -2^63).
  private val int64Ops = Map[Bindable, (Long, Long) => Long](
    Intrinsic.Add.name -> (_ + _),
    Intrinsic.Sub.name -> (_ - _),
    Intrinsic.Mul.name -> (_ * _),
    Intrinsic.Div.name -> PredefImpl.floorDivInt64,
    Intrinsic.Mod.name -> PredefImpl.floorModInt64,
    Intrinsic.ShiftLeft.name -> PredefImpl.shiftLeftInt64,
    Intrinsic.ShiftRight.name -> PredefImpl.shiftRightInt64,
    Intrinsic.ShiftRightUnsigned.name -> PredefImpl.shiftRightUnsignedInt64
  )

  inline def binary[A](
      pack: PackageName,
      name: Bindable,
      inline left: Expr[A],
      inline right: Expr[A]
  ): Option[Expr[Nothing]] =
    if (pack == PackageName.PredefName)
      intOps.get(name) match {
        case Some(op) =>
          (left, right) match {
            case (Literal(Lit.Integer(a)), Literal(Lit.Integer(b)))
                if a.bitLength <= MaxIntBits && b.bitLength <= MaxIntBits =>
              op(a, b)
            case _ => None
          }
        case None => None
      }
    else if (pack == Int64Intrinsics.packageName)
      int64Ops.get(name) match {
        case Some(op) =>
          (left, right) match {
            case (Literal(Lit.Int64(a)), Literal(Lit.Int64(b))) =>
              Some(Literal(Lit.Int64(op(a, b))))
            case _ => None
          }
        case None => None
      }
    else None
}
