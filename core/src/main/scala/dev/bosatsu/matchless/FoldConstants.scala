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

/** Literal operations exposed by global inlining. Arguments are by name so
  * that we only resolve local bindings for a recognized primitive.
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

  def global[A](g: Global[A]): CheapExpr[A] =
    g match {
      case Global(_, Int64Intrinsics.packageName, Intrinsic.MinValue.name) =>
        LitInt64(Long.MinValue)
      case Global(_, Int64Intrinsics.packageName, Intrinsic.MaxValue.name) =>
        LitInt64(Long.MaxValue)
      case _ => g
    }

  def unary(
      pack: PackageName,
      name: Bindable,
      arg: => Expr[?],
      foldConstants: Boolean
  ): Option[Expr[Nothing]] =
    if (foldConstants && pack == PackageName.PredefName && name == charToInt)
      arg match {
        case Literal(c: Lit.Chr) => Some(Literal(Lit.fromInt(c.toCodePoint)))
        case _                   => None
      }
    else if (
      foldConstants && pack == Int64Intrinsics.packageName &&
      name == Intrinsic.Int64ToInt.name
    )
      arg match {
        case LitInt64(value) => Some(Literal(Lit(value)))
        case _               => None
      }
    else
      // These two conversions also fold during ordinary local cleanup.
      Int64Intrinsics.literalConversion(pack, name).flatMap { convert =>
        arg match {
          case Literal(Lit.Integer(value)) =>
            Some(convert(value) match {
              case LiteralConversion.Value(bits)     => LitInt64(bits)
              case LiteralConversion.SomeValue(bits) => OptionExpr.some(LitInt64(bits))
              case LiteralConversion.NoValue         => OptionExpr.None
            })
          case _ => None
        }
      }

  private val intOps = Map[Bindable, (BigInteger, BigInteger) => BigInteger](
    PredefNames.add -> (_.add(_)),
    PredefNames.sub -> (_.subtract(_)),
    PredefNames.mul -> (_.multiply(_)),
    PredefNames.div -> PredefImpl.divBigInteger,
    mod -> PredefImpl.modBigInteger,
    shiftLeft -> PredefImpl.shiftLeft,
    PredefNames.shift_right_Int -> PredefImpl.shiftRight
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

  def binary(
      pack: PackageName,
      name: Bindable,
      left: => Expr[?],
      right: => Expr[?]
  ): Option[Expr[Nothing]] =
    if (pack == PackageName.PredefName && (intOps.contains(name) || name == divMod))
      (left, right) match {
        case (Literal(Lit.Integer(a)), Literal(Lit.Integer(b)))
            if a.bitLength <= MaxIntBits && b.bitLength <= MaxIntBits =>
          if (name == divMod) {
            val (q, r) = PredefImpl.divModBigInteger(a, b)
            Option.when(q.bitLength <= MaxIntBits && r.bitLength <= MaxIntBits) {
              App(MakeStruct(2), NonEmptyList.of(Literal(Lit(q)), Literal(Lit(r))))
            }
          } else {
            val shift = name == shiftLeft || name == PredefNames.shift_right_Int
            if (shift && b.abs.bitLength > MaxShiftBits) None
            else {
              val result = intOps(name)(a, b)
              Option.when(result.bitLength <= MaxIntBits)(Literal(Lit(result)))
            }
          }
        case _ => None
      }
    else if (pack == Int64Intrinsics.packageName)
      int64Ops.get(name).flatMap { op =>
        (left, right) match {
          case (LitInt64(a), LitInt64(b)) => Some(LitInt64(op(a, b)))
          case _                          => None
        }
      }
    else None
}
