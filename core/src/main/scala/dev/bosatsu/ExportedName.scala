package dev.bosatsu

import cats.data.{NonEmptyList, Validated, ValidatedNel}
import cats.implicits._
import cats.parse.{Parser => P}
import org.typelevel.paiges.{Doc, Document}
import scala.util.hashing.MurmurHash3

import rankn.TypeEnv

sealed abstract class ExportedName[+T] { self: Product =>
  def name: Identifier
  def tag: T

  def nameKind: String = self match {
    case ExportedName.Binding(_, _)     => "binding"
    case ExportedName.TypeName(_, _)    => "typename"
    case ExportedName.Constructor(_, _) => "constructor"
  }

  // It is really important to cache the hashcode and these large dags if
  // we use them as hash keys
  final override val hashCode: Int =
    MurmurHash3.caseClassHash(this: @unchecked)

  /** Given name, in the current type environment and fully typed lets what does
    * it correspond to?
    */
  private def toReferants[A](
      letValue: Option[rankn.Type],
      definedType: Option[rankn.DefinedType[A]],
      typeAlias: Option[rankn.TypeAlias[A]]
  ): Option[NonEmptyList[ExportedName[Referant[A]]]] =
    this match {
      case ExportedName.Binding(n, _) =>
        letValue.map { tpe =>
          NonEmptyList.one(ExportedName.Binding(n, Referant.Value(tpe)))
        }
      case ExportedName.TypeName(nm, _) =>
        definedType
          .map { dt =>
            NonEmptyList.one(ExportedName.TypeName(nm, Referant.DefinedT(dt)))
          }
          .orElse(
            typeAlias.map { ta =>
              NonEmptyList
                .one(ExportedName.TypeName(nm, Referant.TypeAliasT(ta)))
            }
          )
      case ExportedName.Constructor(nm, _) =>
        // export the type and all constructors
        definedType.map { dt =>
          val cons = dt.constructors.map { cf =>
            ExportedName.Constructor(cf.name, Referant.Constructor(dt, cf))
          }
          val t = ExportedName.TypeName(nm, Referant.DefinedT(dt))
          NonEmptyList(t, cons)
        }
    }
}

object ExportedName {
  case class Binding[T](name: Identifier.Bindable, tag: T)
      extends ExportedName[T]
  case class TypeName[T](name: Identifier.Constructor, tag: T)
      extends ExportedName[T]
  case class Constructor[T](name: Identifier.Constructor, tag: T)
      extends ExportedName[T]

  private val consDoc = Doc.text("()")

  implicit val document: Document[ExportedName[Unit]] = {
    val di = Document[Identifier]
    Document.instance[ExportedName[Unit]] {
      case Binding(n, _)     => di.document(n)
      case TypeName(n, _)    => di.document(n)
      case Constructor(n, _) => di.document(n) + consDoc
    }
  }

  val parser: P[ExportedName[Unit]] =
    Identifier.bindableParser
      .map(Binding(_, ()))
      .orElse(
        (Identifier.consParser ~ P.string("()").?)
          .map {
            case (n, None)    => TypeName(n, ())
            case (n, Some(_)) => Constructor(n, ())
          }
      )

  /** Build exports into referants given a typeEnv The only error we have have
    * here is if we name an export we didn't define Note a name can be two
    * things:
    *   1. a type 2. a value (e.g. a let or a constructor function)
    */
  def buildExports[E, V, R, D](
      nm: PackageName,
      exports: List[ExportedName[E]],
      typeEnv: rankn.TypeEnv[V],
      lets: List[(Identifier.Bindable, R, TypedExpr[D])]
  )(implicit
      ev: V <:< Kind.Arg
  ): ValidatedNel[ExportedName[E], List[ExportedName[Referant[V]]]] = {

    val letMap = lets.iterator.map { case (n, _, t) => (n, t) }.toMap

    def expName[A](
        ename: ExportedName[A]
    ): Option[NonEmptyList[ExportedName[Referant[V]]]] = {
      import ename.name
      val letValue: Option[rankn.Type] =
        name.toBindable
          .flatMap { bn =>
            letMap
              .get(bn)
              .map(_.getType)
              .orElse {
                // It could be an external or imported value in the TypeEnv
                typeEnv.getValue(nm, bn)
              }
          }
      val optDT =
        name.toConstructor
          .flatMap { cn =>
            typeEnv.getType(nm, dev.bosatsu.TypeName(cn))
          }
      val optAlias =
        name.toConstructor
          .flatMap { cn =>
            typeEnv.getTypeAlias(nm, dev.bosatsu.TypeName(cn))
          }

      ename.toReferants(letValue, optDT, optAlias)
    }

    def expName1[A](
        ename: ExportedName[A]
    ): ValidatedNel[ExportedName[A], List[ExportedName[Referant[V]]]] =
      expName(ename) match {
        case None    => Validated.invalid(NonEmptyList.of(ename))
        case Some(v) => Validated.valid(v.toList)
      }

    // we need the distinct because each constructor exports all the constructors
    // maybe this shouldn't be the case... but it is
    exports.traverse(expName1).map(_.flatten.distinct)
  }

  def typeEnvFromExports[A](
      packageName: PackageName,
      exports: List[ExportedName[Referant[A]]]
  ): TypeEnv[A] =
    exports.foldLeft((TypeEnv.empty): TypeEnv[A]) { (te, exp) =>
      exp.tag.addTo(packageName, exp.name, te)
    }
}
