package dev.bosatsu

import cats.data.NonEmptyList
import dev.bosatsu.Identifier.Bindable
import dev.bosatsu.rankn.{DefinedType, Type, TypeEnv}
import java.math.BigInteger

/** The `Bosatsu/Num/Int64` bindings that the compiler replaces by name.
  *
  * Matchless lowers `eq_Int64` and `cmp_Int64` to the builtin signed 64-bit
  * compare. Lowering and the Matchless cleanup fold `int_to_Int64` and
  * `int_low_bits_to_Int64` applied to an `Int` literal into a constant (see
  * `literalConversion`), so the interpreter and every code generator
  * receive an `Int64` constant. They fold `float64_bits_to_Int64` and
  * `int64_bits_to_Float64` applied to a literal in the same way. Before
  * publishing each inlining summary, Matchless also folds the signed
  * bounds, arithmetic, `and_Int64`, shifts and the conversion back to `Int`
  * on known operands.
  *
  * These rewrites only look at the package and binding name. They agree
  * with the runtimes only when `Int64` is an external type, which each
  * backend stores directly as a 64-bit integer (the C runtime packs it into
  * the `BValue`), and each rewritten name is an external with the core
  * type.
  *
  * The compiler establishes that precondition as follows. Library builds
  * reject `Bosatsu/` packages outside the core library, both in their own
  * sources and in their dependencies. Loose compilation (`tool` commands,
  * `compile-packages` and `emit-c`) has no library identity. There, every
  * package named `Bosatsu/Num/Int64` must pass `checkPackage` when it is
  * type-checked from source (`PackageCustoms.assemble`) or decoded from an
  * artifact (`ProtoConverter.packagesFromProto`). Every such interface must
  * pass `checkInterface` when it is decoded (`ProtoConverter`). Interfaces
  * derived from a checked package need no further check.
  *
  * These checks cover the Bosatsu declarations, not native code. Calls that
  * are not rewritten, such as `int_low_bits_to_Int64(x)` with a non-literal
  * `x` or `cmp_Int64` passed as a value, still run the external's native
  * implementation. The rewrites therefore also assume that implementation
  * keeps the standard runtime's representation and results. Each backend's
  * built-in Int64 externals do. A provider that binds these symbols itself,
  * as `emit-c` allows, must as well. Verifying that belongs to core-source
  * identity checks, not to this object.
  *
  * Adding a case to `Intrinsic` adds it to both checks.
  */
object Int64Intrinsics {
  val packageName: PackageName = ReservedPackage.Int64.name
  val typeName: TypeName = ReservedPackage.Int64.typeName("Int64")
  val int64Type: Type.TyConst = Type.Int64Type

  private val comparisonType: Type =
    Type.TyConst(Type.Const.predef(PredefName.typeName("Comparison")))

  private def binary(result: Type): Type =
    Type.Fun(NonEmptyList.of(int64Type, int64Type), result)

  enum Intrinsic(val name: Bindable, val expectedType: Type) derives CanEqual {
    // Lowered to the builtin signed 64-bit compare.
    case EqInt64
        extends Intrinsic(
          ReservedPackage.Int64.value("eq_Int64"),
          binary(Type.BoolType)
        )
    case CmpInt64
        extends Intrinsic(
          ReservedPackage.Int64.value("cmp_Int64"),
          binary(comparisonType)
        )
    // Folded to a constant when applied to a literal.
    case IntToInt64
        extends Intrinsic(
          ReservedPackage.Int64.value("int_to_Int64"),
          Type.Fun(Type.IntType, Type.TyApply(Type.OptionType, int64Type))
        )
    case IntLowBitsToInt64
        extends Intrinsic(
          ReservedPackage.Int64.value("int_low_bits_to_Int64"),
          Type.Fun(Type.IntType, int64Type)
        )
    // The same 64 bits as the other type. FoldConstants.literalKeepsBits
    // says which NaN literals are not folded.
    case Int64BitsToFloat64
        extends Intrinsic(
          ReservedPackage.Int64.value("int64_bits_to_Float64"),
          Type.Fun(int64Type, Type.Float64Type)
        )
    case Float64BitsToInt64
        extends Intrinsic(
          ReservedPackage.Int64.value("float64_bits_to_Int64"),
          Type.Fun(Type.Float64Type, int64Type)
        )
    case Int64ToInt
        extends Intrinsic(
          ReservedPackage.Int64.value("int64_to_Int"),
          Type.Fun(int64Type, Type.IntType)
        )
    // Folded during global inlining.
    case MinValue
        extends Intrinsic(ReservedPackage.Int64.value("min_value_Int64"), int64Type)
    case MaxValue
        extends Intrinsic(ReservedPackage.Int64.value("max_value_Int64"), int64Type)
    case Add
        extends Intrinsic(ReservedPackage.Int64.value("add_Int64"), binary(int64Type))
    case Sub
        extends Intrinsic(ReservedPackage.Int64.value("sub_Int64"), binary(int64Type))
    case Mul
        extends Intrinsic(ReservedPackage.Int64.value("mul_Int64"), binary(int64Type))
    case Div
        extends Intrinsic(ReservedPackage.Int64.value("div_Int64"), binary(int64Type))
    case Mod
        extends Intrinsic(ReservedPackage.Int64.value("mod_Int64"), binary(int64Type))
    case ShiftLeft
        extends Intrinsic(ReservedPackage.Int64.value("shift_left_Int64"), binary(int64Type))
    case ShiftRight
        extends Intrinsic(ReservedPackage.Int64.value("shift_right_Int64"), binary(int64Type))
    case ShiftRightUnsigned
        extends Intrinsic(
          ReservedPackage.Int64.value("shift_right_unsigned_Int64"),
          binary(int64Type)
        )
    case And
        extends Intrinsic(ReservedPackage.Int64.value("and_Int64"), binary(int64Type))
  }

  // A Matchless pass can refer to an Intrinsic before this object loads.
  // Its cases use our type constructors, so do not read Intrinsic.values
  // during that initialization.
  private lazy val intrinsicByName: Map[Identifier, Intrinsic] =
    Intrinsic.values.iterator.map(i => (i.name: Identifier, i)).toMap

  /** The intrinsic that a reference to `pack::name` denotes, if any. */
  def get(pack: PackageName, name: Identifier): Option[Intrinsic] =
    if (pack == packageName) intrinsicByName.get(name)
    else None

  /** The constant that a conversion intrinsic applied to an `Int` literal
    * denotes. Keep folding these calls even when the literal argument only
    * becomes visible after inlining.
    */
  enum LiteralConversion derives CanEqual {
    // `int_low_bits_to_Int64(literal)`
    case Value(value: Long)
    // `int_to_Int64(literal)` for a literal in the signed 64-bit range
    case SomeValue(value: Long)
    // `int_to_Int64(literal)` for any other literal
    case NoValue
  }

  private val lowBitsOfLiteral: BigInteger => LiteralConversion =
    literal => LiteralConversion.Value(literal.longValue)

  private val checkedLiteral: BigInteger => LiteralConversion =
    literal =>
      // bitLength leaves out the sign bit, so at most 63 bits is exactly
      // the range from -2^63 through 2^63 - 1.
      if (literal.bitLength <= 63)
        LiteralConversion.SomeValue(literal.longValue)
      else LiteralConversion.NoValue

  /** What `pack::name` applied to an `Int` literal evaluates to, when
    * `pack::name` is a conversion intrinsic. Lowering folds a call it can
    * see and the Matchless cleanup folds one that inlining exposes. Both
    * fold through this function, so they cannot disagree. Looking up the
    * name first lets a caller skip finding the argument's value for the
    * many calls that are not conversions.
    */
  def literalConversion(
      pack: PackageName,
      name: Identifier
  ): Option[BigInteger => LiteralConversion] =
    get(pack, name).flatMap {
      case Intrinsic.IntLowBitsToInt64 => Some(lowBitsOfLiteral)
      case Intrinsic.IntToInt64        => Some(checkedLiteral)
      case _                          => None
    }

  enum Violation derives CanEqual {
    // `Int64` is missing, or is a struct, enum, alias or parameterized type.
    case Int64NotExternal
    // The name is bound by a `def` or other let rather than an `external def`.
    case NotExternalDef(intrinsic: Intrinsic)
    case WrongType(intrinsic: Intrinsic, found: Type)
  }

  /** The ways a `Bosatsu/Num/Int64` package or interface differs from the core
    * declarations that the intrinsics assume.
    *
    * `localTypeNames` are the types the package declares, so a local `Bool`
    * renders differently from `Bosatsu/Predef::Bool`.
    */
  final case class Mismatch(
      violations: NonEmptyList[Violation],
      localTypeNames: Set[TypeName]
  ) {
    private def showType(t: Type): String =
      TypeRenderer.render(
        t,
        TypeRenderer.Context(packageName, localTypeNames),
        80
      )

    private def describe(v: Violation): String =
      v match {
        case Violation.Int64NotExternal =>
          "Int64 must be declared `external type Int64`"
        case Violation.NotExternalDef(i) =>
          val declaration = if (i.expectedType.sameAs(int64Type)) "external" else "external def"
          s"${i.name.sourceCodeRepr} must be declared `$declaration` with type ${showType(i.expectedType)}"
        case Violation.WrongType(i, found) =>
          s"${i.name.sourceCodeRepr} must have type ${showType(i.expectedType)}, found ${showType(found)}"
      }

    def message: String =
      violations.iterator
        .map(v => "\n  - " + describe(v))
        .mkString(
          s"${packageName.asString} must match the core library, because the compiler replaces these bindings with built-in operations:",
          "",
          s"\nUse ${packageName.asString} from the core library instead of defining it."
        )
  }

  private def localTypeNames(types: TypeEnv[Kind.Arg]): Set[TypeName] =
    types.definedTypes.keysIterator.collect {
      case (pn, tn) if pn == packageName => tn
    }.toSet

  private def isExternalType(dt: DefinedType[Kind.Arg]): Boolean =
    // Structs and enums always have at least one constructor.
    dt.isOpaque && dt.typeParams.isEmpty

  /** Check a package implementation, from source or decoded from an artifact.
    */
  def checkPackage[A](pack: Package.Typed[A]): Option[Mismatch] =
    if (pack.name != packageName) None
    else {
      val types = pack.types
      val letNames = pack.lets.iterator.map(_._1).toSet
      val int64 =
        if (types.getType(packageName, typeName).exists(isExternalType)) Nil
        else Violation.Int64NotExternal :: Nil
      val defs = Intrinsic.values.toList.flatMap { i =>
        // TypeEnv values hold exactly the externals.
        types.getExternalValue(packageName, i.name) match {
          case Some(found) =>
            if (found.sameAs(i.expectedType)) Nil
            else Violation.WrongType(i, found) :: Nil
          case None =>
            if (letNames(i.name)) Violation.NotExternalDef(i) :: Nil
            else Nil
        }
      }
      NonEmptyList
        .fromList(int64 ::: defs)
        .map(Mismatch(_, localTypeNames(types)))
    }

  /** Check a decoded interface. An interface cannot distinguish an external
    * type from a struct exported without constructors, or an `external def`
    * from a `def`, so this checks only the visible shape and types. The
    * representation of literals is fixed. checkPackage covers the
    * implementation wherever it enters a compilation.
    */
  def checkInterface(iface: Package.Interface): Option[Mismatch] =
    if (iface.name != packageName) None
    else {
      val int64Const = int64Type.tpe
      val int64 =
        if (
          iface.exports.exists { exp =>
            exp.tag match {
              case Referant.DefinedT(dt) =>
                (dt.toTypeConst == int64Const) && !isExternalType(dt)
              case Referant.Constructor(dt, _) =>
                dt.toTypeConst == int64Const
              case Referant.TypeAliasT(ta) =>
                ta.toTypeConst == int64Const
              case Referant.Value(_) => false
            }
          }
        ) Violation.Int64NotExternal :: Nil
        else Nil
      val defs = iface.exports.flatMap {
        case ExportedName.Binding(name, Referant.Value(found)) =>
          intrinsicByName.get(name).toList.flatMap { i =>
            if (found.sameAs(i.expectedType)) Nil
            else Violation.WrongType(i, found) :: Nil
          }
        case _ => Nil
      }
      NonEmptyList
        .fromList(int64 ::: defs)
        .map(Mismatch(_, localTypeNames(iface.exportedTypeEnv)))
    }
}
