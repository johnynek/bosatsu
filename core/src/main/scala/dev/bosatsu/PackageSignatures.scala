package dev.bosatsu

import _root_.bosatsu.{TypedAst => proto}
import cats.{Order, Show}
import cats.syntax.all._
import dev.bosatsu.ProtoConverter.{DecodeState, Tab, getId, lookup, runTab}
import dev.bosatsu.hashing.Algo
import dev.bosatsu.graph.Toposort
import dev.bosatsu.library.{Name, Version}
import dev.bosatsu.rankn.{Type, TypeEnv}
import dev.bosatsu.tool.{CliException, CompilerApi, PackageBindings}
import dev.bosatsu.tool.PackageBindings.{
  CheckedBinding,
  CheckedScopeMap,
  PackageOwner,
  Scope
}
import scala.annotation.unused
import scala.collection.immutable.{SortedMap, SortedSet}
import scala.collection.mutable
import scala.util.{Failure, Success, Try}

/** The compile-time view of a group. Published libraries and implementation
  * bundles keep their full-fidelity codec.
  */
object PackageSignatures {
  @unused private given canEqualBuildScopeValue
      : CanEqual[proto.BuildScope.Value, proto.BuildScope.Value] =
    CanEqual.derived
  private val exportOrder =
    Ordering.by[ExportedName[Referant[Kind.Arg]], (Identifier, String)](e =>
      (e.name, e.nameKind)
    )

  private def publicConstructors(iface: Package.Interface): Set[Type.Const] =
    iface.exports.iterator.collect {
      case ExportedName.Constructor(_, Referant.Constructor(dt, _)) =>
        dt.toTypeConst
    }.toSet

  private[bosatsu] def isCanonical(iface: Package.Interface): Boolean = {
    val exports = iface.exports
    lazy val public = publicConstructors(iface)
    exports.iterator.zip(exports.iterator.drop(1)).forall(exportOrder.lteq) &&
    exports.forall {
      case ExportedName.TypeName(_, Referant.DefinedT(dt)) =>
        dt.isOpaque || public(dt.toTypeConst)
      case _ => true
    }
  }

  def canonical(iface: Package.Interface): Package.Interface = {
    val public = publicConstructors(iface)
    val exports = iface.exports.map {
      case ExportedName.TypeName(n, Referant.DefinedT(dt))
          if !dt.isOpaque && !public(dt.toTypeConst) =>
        ExportedName.TypeName(n, Referant.DefinedT(dt.toOpaque))
      case other => other
    }
    // Export declarations are a set. Constructor order *inside* a type
    // determines its runtime tags and must survive serialization.
    iface.copy(exports = exports.sorted(using exportOrder))
  }

  private[bosatsu] lazy val predef: Package.Interface =
    Package.interfaceOf(PackageMap.predefCompiled)

  private def encodeRoot(iface: Package.Interface): Try[proto.Interface] = {
    val public = canonical(iface)
    ProtoConverter
      .interfaceToProto(public)
      .map(
        _.withSignatureDependencies(
          proto.InterfaceDependencies(public.exposedDepPackages.map(_.asString))
        )
      )
  }

  def encode(interfaces: List[Package.Interface]): Try[proto.Interfaces] =
    interfaces.sortBy(_.name).traverse(encodeRoot).map(proto.Interfaces(_))

  private[bosatsu] def interfaceDigest(
      iface: Package.Interface
  ): Try[InterfaceDigest] =
    encodeRoot(iface).map { entry =>
      InterfaceDigest(
        iface.name,
        Algo.hashBytes[Algo.Blake3](entry.toByteArray).hex
      )
    }

  final private[bosatsu] case class InterfaceDigest(
      packageName: PackageName,
      blake3: String
  )

  /** `referrer` needs `packageName`, which `ownerScope` provides. */
  final private[bosatsu] case class RequirementBinding(
      referrer: Scope,
      packageName: PackageName,
      ownerScope: Scope
  ) {
    def owner: PackageOwner = PackageOwner(ownerScope, packageName)
  }

  final private[bosatsu] case class MemberRequirements(
      member: PackageName,
      bindings: List[RequirementBinding],
      interfaces: List[InterfaceDigest]
  )

  sealed private[bosatsu] trait ParsedBuildRequirements
  private[bosatsu] object ParsedBuildRequirements {
    final case class Legacy(interfaces: List[InterfaceDigest])
        extends ParsedBuildRequirements
    final case class Scoped(members: List[MemberRequirements])
        extends ParsedBuildRequirements
  }

  private def scopeToProto(scope: Scope): Tab[proto.BuildScope] = {
    import proto.BuildScope.Value

    val value: Tab[Value] = scope match {
      case Scope.Member(name) => getId(name.asString).map(Value.Member(_))
      case Scope.Local(name)  =>
        getId(name.asString).map(Value.LocalSignature(_))
      case Scope.Library((name, version)) =>
        getId(name.name).map(id =>
          Value.Library(proto.LibIdentity(id, Some(version.toProto)))
        )
      case Scope.Predef => (Value.Predef(proto.PredefScope()): Value).pure[Tab]
    }
    value.map(proto.BuildScope(_))
  }

  private def digestToProto(
      digest: InterfaceDigest
  ): Tab[proto.InterfaceRequirement] =
    (getId(digest.packageName.asString), getId(digest.blake3))
      .mapN(proto.InterfaceRequirement(_, _))

  private def encodeRequirements(
      requirements: Tab[proto.BuildRequirements]
  ): Try[proto.BuildRequirements] =
    runTab(requirements).map { case (state, result) =>
      result.withStrings(state.strings.inOrder)
    }

  /** The one encoder for scoped requirements. A binding's owner provides the
    * binding's package, so the wire record stores that package name once.
    */
  private[bosatsu] def scopedRequirementsToProto(
      members: List[MemberRequirements]
  ): Try[proto.BuildRequirements] = {
    val encoded = members.traverse { member =>
      val bindings = member.bindings.traverse { binding =>
        (
          scopeToProto(binding.referrer),
          getId(binding.packageName.asString),
          scopeToProto(binding.ownerScope)
        ).mapN { (referrer, packageName, owner) =>
          proto.ScopedBindingRequirement(
            Some(referrer),
            packageName,
            Some(owner)
          )
        }
      }
      (
        getId(member.member.asString),
        bindings,
        member.interfaces.traverse(digestToProto)
      )
        .mapN(proto.MemberBuildRequirements(_, _, _))
    }
    encodeRequirements(
      encoded.map(encodedMembers =>
        proto.BuildRequirements(scopedVersion = 1, members = encodedMembers)
      )
    )
  }

  /** Serialize the exact checked owners retained by scoped compilation. */
  private[bosatsu] def buildRequirements[Path](
      group: CompilerApi.CompiledGroup[Path]
  ): Try[proto.BuildRequirements] = group.context match {
    case CompilerApi.CompilationContext.Legacy(dependencies) =>
      dependencies.traverse(interfaceDigest).flatMap { digests =>
        encodeRequirements(
          digests.traverse(digestToProto).map(proto.BuildRequirements(_))
        )
      }
    case CompilerApi.CompilationContext.Scoped(members) =>
      scopedBuildRequirements(members, interfaceDigest)
  }

  private[bosatsu] def scopedBuildRequirements[Path](
      members: Map[PackageName, CompilerApi.ScopedCompiledMember[Path]],
      digest: Package.Interface => Try[InterfaceDigest]
  ): Try[proto.BuildRequirements] = {
    // An exact owner's outgoing bindings and signature are fixed for the
    // group, including the providers of any re-exports.
    val digests =
      mutable.TreeMap.empty[PackageOwner, Try[InterfaceDigest]](using
        PackageBindings.packageOwnerOrdering
      )
    members.toList
      .sortBy(_._1)
      .traverse { case (member, compiled) =>
        val bindings = compiled.bindings.sortBy(_.key)(using
          PackageBindings.bindingKeyOrdering
        )
        val externalOwners = bindings.iterator
          .filter { binding =>
            binding.owner.scope match {
              case Scope.Library(_) | Scope.Local(_) => true
              case _                                 => false
            }
          }
          .map(_.owner)
          .toList
        // Closure validation rejects competing owners of the same visible name.
        val ownersByName = SortedMap.from(
          externalOwners.map(owner => owner.packageName -> owner)
        )
        val dependencies = compiled.publicDependencies.iterator
          .map(iface => iface.name -> iface)
          .toMap
        val interfaceRecords =
          ownersByName.valuesIterator.toList.traverse { owner =>
            dependencies
              .get(owner.packageName)
              .fold[Try[InterfaceDigest]](
                Failure(
                  CliException.Basic(
                    s"missing selected public interface ${owner.packageName.asString} for ${member.asString}"
                  )
                )
              )(iface => digests.getOrElseUpdate(owner, digest(iface)))
          }
        interfaceRecords.map { interfaces =>
          // A checked binding's owner always provides the binding's package.
          val records = bindings.map { binding =>
            RequirementBinding(
              binding.key.referrer,
              binding.key.requiredPackage,
              binding.owner.scope
            )
          }
          MemberRequirements(member, records, interfaces)
        }
      }
      .flatMap(scopedRequirementsToProto)
  }

  /** Decode legacy and scoped metadata without erasing the format distinction.
    */
  private[bosatsu] def parseBuildRequirements(
      requirements: proto.BuildRequirements
  ): Try[ParsedBuildRequirements] = Try {
    val decodeState = DecodeState.init(requirements.strings)
    val packagesById = mutable.Map.empty[Int, PackageName]
    val digestsById = mutable.Map.empty[Int, String]

    def readString(id: Int, what: String): String =
      lookup(id, what).run(decodeState).get

    def parsePackage(id: Int, what: String): PackageName =
      packagesById.getOrElseUpdate(
        id, {
          val raw = readString(id, what)
          PackageName
            .parse(raw)
            .getOrElse(throw CliException.Basic(s"invalid $what '$raw'"))
        }
      )

    def parseDigest(raw: proto.InterfaceRequirement): InterfaceDigest = {
      val name = parsePackage(raw.packageName, "interface requirement package")
      if (name.isPredef)
        throw CliException.Basic("Predef cannot have an interface requirement")
      val digest = digestsById.getOrElseUpdate(
        raw.interfaceBlake3, {
          val hex = readString(
            raw.interfaceBlake3,
            s"BLAKE3 interface requirement for $name"
          )
          if (Algo.parseHashHex(Algo.blake3Algo).parseAll(hex).isLeft)
            throw CliException.Basic(
              s"invalid BLAKE3 interface requirement for $name"
            )
          hex
        }
      )
      InterfaceDigest(name, digest)
    }

    def parseDigests(
        records: Seq[proto.InterfaceRequirement]
    ): List[InterfaceDigest] = {
      val parsed = records.toList.map(parseDigest)
      val names = parsed.map(_.packageName).sorted
      if (
        names.zip(names.drop(1)).exists { case (left, right) => left == right }
      )
        throw CliException.Basic("duplicate interface requirement")
      parsed.sortBy(_.packageName)
    }

    def parseScope(raw: proto.BuildScope): Scope = raw.value match {
      case proto.BuildScope.Value.Member(name) =>
        Scope.Member(parsePackage(name, "scope member"))
      case proto.BuildScope.Value.LocalSignature(name) =>
        Scope.Local(parsePackage(name, "scope local signature"))
      case proto.BuildScope.Value.Library(identity) =>
        val name =
          readString(identity.name, "library name in build requirements")
        if (name.isEmpty)
          throw CliException.Basic("missing library name in build requirements")
        val version = identity.version
          .flatMap(Version.fromProtoChecked)
          .getOrElse(
            throw CliException.Basic(
              "invalid library version in build requirements"
            )
          )
        Scope.Library(Name(name) -> version)
      case proto.BuildScope.Value.Predef(_) => Scope.Predef
      case proto.BuildScope.Value.Empty     =>
        throw CliException.Basic("missing requirement scope")
    }

    requirements.scopedVersion match {
      case 0 =>
        if (requirements.members.nonEmpty)
          throw CliException.Basic(
            "legacy build requirements cannot contain member records"
          )
        ParsedBuildRequirements.Legacy(parseDigests(requirements.interfaces))
      case 1 =>
        if (requirements.interfaces.nonEmpty)
          throw CliException.Basic(
            "scoped build requirements cannot contain legacy interfaces"
          )
        val members = requirements.members.toList
          .map { record =>
            val member = parsePackage(record.memberName, "requirement member")
            val bindings = record.bindings.toList.map { raw =>
              val referrer = parseScope(
                raw.referrer.getOrElse(
                  throw CliException.Basic("missing binding referrer scope")
                )
              )
              referrer match {
                case Scope.Predef =>
                  throw CliException.Basic(
                    "Predef cannot be a binding referrer"
                  )
                case _ => ()
              }
              val packageName = parsePackage(raw.packageName, "binding package")
              val ownerScope = parseScope(
                raw.owner.getOrElse(
                  throw CliException.Basic("missing binding owner scope")
                )
              )
              RequirementBinding(referrer, packageName, ownerScope)
            }
            val bindingKeys = bindings
              .map(binding =>
                PackageBindings
                  .BindingKey(binding.referrer, binding.packageName)
              )
              .sorted(using PackageBindings.bindingKeyOrdering)
            if (
              bindingKeys.zip(bindingKeys.drop(1)).exists {
                case (left, right) =>
                  PackageBindings.bindingKeyOrdering.compare(left, right) == 0
              }
            )
              throw CliException.Basic(
                s"duplicate binding record for ${member.asString}"
              )

            val ownerByPackage = bindings.foldLeft(
              SortedMap.empty[PackageName, PackageOwner]
            ) { (owners, binding) =>
              owners.get(binding.packageName) match {
                case Some(existing)
                    if !PackageBindings.samePackageOwner(
                      existing,
                      binding.owner
                    ) =>
                  throw CliException.Basic(
                    s"contradictory owners for ${binding.packageName.asString} in ${member.asString}"
                  )
                case _ => owners.updated(binding.packageName, binding.owner)
              }
            }
            val interfaces = parseDigests(record.interfaces)
            val externalNames = ownerByPackage.valuesIterator
              .collect {
                case PackageOwner(
                      Scope.Library(_) | Scope.Local(_),
                      packageName
                    ) =>
                  packageName
              }
              .toList
              .distinct
              .sorted
            val interfaceNames = interfaces.map(_.packageName)
            if (externalNames != interfaceNames)
              throw CliException.Basic(
                s"interface requirements do not match selected library owners for ${member.asString}"
              )
            bindings.foreach { binding =>
              binding.owner.scope match {
                case Scope.Member(owner)
                    if owner != binding.owner.packageName =>
                  throw CliException.Basic(
                    "source binding owner and package disagree"
                  )
                case Scope.Local(owner) if owner != binding.owner.packageName =>
                  throw CliException.Basic(
                    "local signature binding owner and package disagree"
                  )
                case Scope.Predef if !binding.owner.packageName.isPredef =>
                  throw CliException.Basic(
                    "Predef binding owner must be Bosatsu/Predef"
                  )
                case _ => ()
              }
            }
            // A record is one member's resolved closure. Every binding must be
            // reachable from the member through owners selected by earlier
            // bindings, and at most one release of each library may be visible.
            val scopeOrder = Order[Scope].toOrdering
            val outgoing =
              mutable.TreeMap.empty[Scope, List[Scope]](using scopeOrder)
            bindings.foreach { binding =>
              val from = binding.referrer
              outgoing.update(
                from,
                binding.ownerScope :: outgoing.getOrElse(from, Nil)
              )
            }
            val root = Scope.Member(member)
            val pending = mutable.ArrayDeque[Scope](root)
            val reached = mutable.TreeSet[Scope](root)(using scopeOrder)
            while (pending.nonEmpty) {
              outgoing.getOrElse(pending.removeHead(), Nil).foreach { target =>
                if (reached.add(target)) pending.append(target)
              }
            }
            bindings.find(binding => !reached(binding.referrer)).foreach {
              binding =>
                throw CliException.Basic(
                  show"unjustified binding referrer ${binding.referrer} in ${member.asString}"
                )
            }
            ownerByPackage.valuesIterator
              .map(_.scope)
              .toList
              .collect { case Scope.Library(identity) => identity }
              .groupBy(_._1)
              .foreach { case (libraryName, identities) =>
                if (
                  identities.exists(
                    !PackageBindings.sameLibraryIdentity(_, identities.head)
                  )
                )
                  throw CliException.Basic(
                    s"conflicting visible releases for ${libraryName.name} in ${member.asString}"
                  )
              }
            MemberRequirements(
              member,
              bindings.sortBy(binding =>
                PackageBindings
                  .BindingKey(binding.referrer, binding.packageName)
              )(using PackageBindings.bindingKeyOrdering),
              interfaces
            )
          }
          .sortBy(_.member)
        val memberNames = members.map(_.member)
        if (
          memberNames.zip(memberNames.drop(1)).exists { case (left, right) =>
            left == right
          }
        )
          throw CliException.Basic("duplicate member requirement record")
        val memberSet = memberNames.toSet
        members.iterator.flatMap(_.bindings).foreach { binding =>
          binding.referrer match {
            case Scope.Member(name) if !memberSet(name) =>
              throw CliException.Basic(
                s"unknown binding referrer member ${name.asString}"
              )
            case _ => ()
          }
          binding.owner.scope match {
            case Scope.Member(name) if !memberSet(name) =>
              throw CliException.Basic(
                s"unknown binding owner member ${name.asString}"
              )
            case Scope.Local(name) if memberSet(name) =>
              throw CliException.Basic(
                s"local signature owner ${name.asString} conflicts with bundle member"
              )
            case Scope.Library(_) if memberSet(binding.owner.packageName) =>
              throw CliException.Basic(
                s"library owner of ${binding.owner.packageName.asString} conflicts with bundle member"
              )
            case _ => ()
          }
        }
        ParsedBuildRequirements.Scoped(members)
      case version =>
        throw CliException.Basic(
          s"unsupported scoped build requirements version $version"
        )
    }
  }

  private[bosatsu] def viewOf(
      entry: proto.Interface,
      iface: Package.Interface
  ): Package.Interface =
    if (entry.signatureDependencies.isDefined) canonical(iface) else iface

  private def hasLocalDefinitions(
      entry: proto.Interface,
      owner: String
  ): Boolean = {
    val names = entry.strings.toIndexedSeq
    val declarations = entry.definedTypes.iterator.map(_.typeConst) ++
      entry.typeAliases.iterator.map(_.typeConst)
    declarations.forall(
      _.flatMap(tc => names.lift(tc.packageName - 1)).contains(owner)
    )
  }

  private[bosatsu] def checkedView(
      entry: proto.Interface,
      iface: Package.Interface
  ): Try[Package.Interface] =
    entry.signatureDependencies match {
      case None        => Success(iface)
      case Some(index) =>
        if (!hasLocalDefinitions(entry, iface.name.asString))
          Failure(
            CliException.Basic(
              s"invalid definition owner in ${iface.name.asString}"
            )
          )
        else if (
          index.exposes.toList != iface.exposedDepPackages.map(_.asString)
        )
          Failure(
            CliException.Basic(
              s"incorrect exposure index for ${iface.name.asString}"
            )
          )
        else Success(canonical(iface))
    }

  // Old writers sometimes used local table pointers for re-exports. Translate
  // those pointers to identities before looking up types, even in the whole-file
  // reader. Only the owning package can supply their current definitions.
  private[bosatsu] def symbolicReferences(
      entry: proto.Interface
  ): proto.Interface =
    if (
      entry.signatureDependencies.isDefined || hasLocalDefinitions(
        entry,
        ProtoConverter.iname(entry)
      )
    )
      entry
    else {
      val strings = entry.strings.toIndexedSeq
      val dts = entry.definedTypes.toIndexedSeq
      val aliases = entry.typeAliases.toIndexedSeq
      val owner = strings.lift(entry.packageName - 1)
      def foreign(tc: proto.TypeConst): Boolean =
        strings.lift(tc.packageName - 1) != owner

      def symbolic(ref: proto.Referant): Option[proto.Referant] =
        ref.referant match {
          case proto.Referant.Referant.DefinedType(dt) =>
            for {
              i <- dt.value.localDefinedTypePtr
              definition <- dts.lift(i - 1)
              tc <- definition.typeConst if foreign(tc)
            } yield ref.withDefinedType(dt.withImportedDefinedType(tc))
          case proto.Referant.Referant.TypeAlias(alias) =>
            for {
              i <- alias.value.localTypeAliasPtr
              definition <- aliases.lift(i - 1)
              tc <- definition.typeConst if foreign(tc)
            } yield ref.withTypeAlias(alias.withImportedTypeAlias(tc))
          case proto.Referant.Referant.Constructor(ctor) =>
            for {
              ptr <- ctor.value.localConstructor
              dt <- dts.lift(ptr.definedTypePtr - 1)
              tc <- dt.typeConst if foreign(tc)
              cf <- dt.constructors.lift(ptr.constructorPtr - 1)
            } yield ref.withConstructor(
              ctor.withImportedConstructor(
                proto.ImportedConstructor(tc.packageName, tc.typeName, cf.name)
              )
            )
          case _ => None
        }

      entry.withExports(entry.exports.map { exp =>
        exp.referant.flatMap(symbolic).fold(exp)(exp.withReferant)
      })
    }

  private def foreignOwner(
      strings: IndexedSeq[String],
      exp: proto.ExportedName
  ): Option[String] =
    exp.referant
      .flatMap { ref =>
        val sum = ref.referant
        sum.definedType
          .flatMap(_.value.importedDefinedType)
          .map(_.packageName)
          .orElse(
            sum.typeAlias.flatMap(_.value.importedTypeAlias).map(_.packageName)
          )
          .orElse(
            sum.constructor
              .flatMap(_.value.importedConstructor)
              .map(_.packageName)
          )
      }
      .map(i =>
        strings
          .lift(i - 1)
          .getOrElse(
            throw CliException.Basic(s"invalid foreign package index $i")
          )
      )

  private[bosatsu] def foreignOwners(entry: proto.Interface): List[String] = {
    val strings = entry.strings.toIndexedSeq
    entry.exports.iterator
      .flatMap(foreignOwner(strings, _))
      .toList
      .distinct
      .sorted
  }

  final private[bosatsu] class PublicInterface(
      publicView: => Package.Interface
  ) {
    lazy val iface: Package.Interface = publicView
    lazy val types: TypeEnv[Kind.Arg] =
      ExportedName.typeEnvFromExports(iface.name, iface.exports)
    lazy val kinds: Map[Type.Const.Defined, Kind] = types.toKindMap
  }
  private[bosatsu] type Providers = Map[PackageName, PublicInterface]
  private[bosatsu] lazy val implicitProviders: Providers =
    Map(predef.name -> PublicInterface(canonical(predef)))

  private[bosatsu] def decode(
      entry: proto.Interface,
      ownerTypes: PackageName => Try[TypeEnv[Kind.Arg]]
  ): Try[Package.Interface] =
    ProtoConverter
      .interfaceFromProto0(
        tc =>
          ownerTypes(tc.toDefined.packageName).flatMap(
            _.toDefinedType(tc)
              .toRight(CliException.Basic(s"missing exported type $tc"))
              .toTry
          ),
        tc =>
          ownerTypes(tc.toDefined.packageName).flatMap(
            _.toTypeAlias(tc)
              .toRight(CliException.Basic(s"missing exported type alias $tc"))
              .toTry
          ),
        entry
      )
      .flatMap { iface =>
        // A public constructor family carries the layout of every case. Only
        // constructors explicitly exported by the owner can be re-exported.
        iface.exports
          .traverse_ { exp =>
            exp.tag match {
              case Referant.Constructor(dt, cf)
                  if dt.packageName != iface.name =>
                ownerTypes(dt.packageName).flatMap { env =>
                  val found = env.getConstructor(dt.packageName, cf.name)
                  Either
                    .cond(
                      found.exists(_._1.toTypeConst == dt.toTypeConst),
                      (),
                      CliException.Basic(
                        show"missing exported constructor ${dt.packageName}::${cf.name}"
                      )
                    )
                    .toTry
                }
              case _ => Success(())
            }
          }
          .as(iface)
      }

  final private[bosatsu] case class Input[P](path: P, label: Option[String]) {
    def display(using Show[P]): String =
      label.fold(path.show)(l => show"$path ($l)")
  }

  final private[bosatsu] class Root(
      val name: PackageName,
      val file: String,
      wire: proto.Interface
  ) {
    // Unselected siblings are indexed by name only, including legacy entries.
    private lazy val entry = symbolicReferences(wire)

    // A re-export's remaining requirements are reachable through its owner,
    // including the RHS of an authoritative alias. Without symbolic re-exports
    // the decoded local exports are already the complete legacy interface.
    private lazy val inspection: (List[String], Option[Package.Interface]) =
      entry.signatureDependencies match {
        case Some(index) => (index.exposes.toList, None)
        case None        =>
          val strings = entry.strings.toIndexedSeq
          val (foreign, local) = entry.exports.toList.partitionMap { exp =>
            foreignOwner(strings, exp).toLeft(exp)
          }
          val partial = decode(
            entry.withExports(local),
            pn =>
              Failure(
                CliException.Basic(
                  show"unexpected foreign reference to $pn in local exports"
                )
              )
          ).get
          val deps = (foreign ::: partial.exposedDepPackages.map(
            _.asString
          )).distinct.sorted
          (deps, Option.when(foreign.isEmpty)(partial))
      }

    def dependencies: List[String] = inspection._1

    def selectedEntry: proto.Interface = entry

    def bind(providers: Providers): PublicInterface = {
      val raw = inspection._2.getOrElse {
        decode(
          entry,
          pn =>
            providers
              .get(pn)
              .map(_.types)
              .toRight(CliException.Basic(show"missing interface for $pn"))
              .toTry
        ).recover { case e =>
          throw CliException.Basic(
            s"cannot decode ${name.asString} in $file: ${e.getMessage}"
          )
        }.get
      }
      val iface =
        if (entry.signatureDependencies.isDefined) raw else canonical(raw)
      val public = PublicInterface(iface)
      // Values and alias bodies must be proper types when bound to the actual
      // owners. Legacy constructor fields may mention private local types
      // whose kinds were never serialized. Keep checking the known arguments
      // and result kinds of applications even when one argument is private.
      type CheckedKind = Either[String, Option[Kind]]
      def checker(allowPrivateLocal: Boolean): Type => CheckedKind =
        Type.foldKinds[CheckedKind](
          k => Right(Some(k)),
          v => Left(s"unbound variable $v"),
          tc => {
            val id = tc.tpe.toDefined
            val local = id.packageName == name
            val kind =
              if (local) public.kinds.get(id)
              else providers.get(id.packageName).flatMap(_.kinds.get(id))
            if (kind.isDefined || (local && allowPrivateLocal)) Right(kind)
            else Left(s"missing exported type $id")
          }
        ) { (_, fn, arg) =>
          (fn, arg).tupled.flatMap {
            case (Some(left), Some(right)) =>
              Kind
                .validApply(left, right, "applied a proper type")(k =>
                  s"expected kind ${k.arg.kind.toDoc.render(80)}, found ${right.toDoc.render(80)}"
                )
                .map(Some(_))
            case (Some(Kind.Type), None) => Left("applied a proper type")
            case (Some(Kind.Cons(_, result)), None) => Right(Some(result))
            case (None, _)                          => Right(None)
          }
        }

      lazy val publicKind = checker(allowPrivateLocal = false)
      lazy val fieldKind = checker(allowPrivateLocal = true)
      def requireValueKind(exp: Identifier, kind: CheckedKind): Unit =
        kind
          .flatMap {
            case Some(k) if !k.isType =>
              Left(s"expected a proper type, found kind ${k.toDoc.render(80)}")
            case _ => Right(())
          }
          .left
          .foreach(msg =>
            throw CliException.Basic(
              show"invalid signature ${name}::${exp} in $file: $msg"
            )
          )

      iface.exports.foreach { exp =>
        exp.tag match {
          case Referant.Value(tpe) =>
            requireValueKind(exp.name, publicKind(tpe))
          case Referant.TypeAliasT(ta) =>
            val params = ta.annotatedTypeParams.map { case (v, k) =>
              (v, k.kind)
            }
            requireValueKind(exp.name, publicKind(Type.forAll(params, ta.rhs)))
          case Referant.Constructor(dt, cf) =>
            val params = (dt.annotatedTypeParams ::: cf.exists).map {
              case (v, k) => (v, k.kind)
            }
            cf.args.foreach(_.signatureTypes.foreach { tpe =>
              requireValueKind(exp.name, fieldKind(Type.forAll(params, tpe)))
            })
          case Referant.DefinedT(_) => ()
        }
      }
      public
    }
  }

  /** Index package roots from directly declared non-library signatures for the
    * shared caller-relative binding validator.
    */
  private[bosatsu] def localInterfaces[P: Show](
      bundles: List[(Input[P], proto.Interfaces)]
  ): Try[List[PackageBindings.LocalInterface[P]]] = Try {
    bundles.flatMap { case (input, bundle) =>
      val display = input.display
      bundle.interfaces.toList.map { entry =>
        val name = entry.strings
          .lift(entry.packageName - 1)
          .flatMap(PackageName.parse)
          .getOrElse(
            throw CliException.Basic(s"invalid root package name in $display")
          )
        if (name.isPredef)
          throw CliException.Basic(
            "Predef cannot be provided by a local signature"
          )
        val root = Root(name, display, entry)
        PackageBindings.LocalInterface(
          name,
          PackageBindings.InterfaceSource(input.path, input.label),
          () =>
            Try(root.dependencies.map { raw =>
              PackageName
                .parse(raw)
                .getOrElse(
                  throw CliException.Basic(
                    s"invalid exposed package '$raw' in ${name.asString}"
                  )
                )
            }).toEither.leftMap(e =>
              s"cannot read signature ${name.asString} in $display: ${e.getMessage}"
            )
        )
      }
    }
  }

  /** Within a stage, materialize external interfaces in dependency order, then
    * compile the sources together. Only an external interface referring back to
    * a source requires a stage boundary. Its actual owner must finish first.
    */
  final private[bosatsu] class Stage private[PackageSignatures] (
      roots: List[Root],
      val sources: List[PackageName]
  ) {
    def bind(available: Providers): Try[Providers] = Try {
      roots.foldLeft(available)((acc, root) =>
        acc.updated(root.name, root.bind(acc))
      )
    }
  }

  /** The selected owner of each external package, before files are combined.
    * Local members and implicit Predef have no entry. A physical file can
    * supply several selected packages or just one root of a wide signature.
    */
  final private[bosatsu] case class Resolution[P](
      stages: List[Stage],
      origins: Map[PackageName, Input[P]]
  ) {
    def checkUsed(
        declared: List[Input[P]]
    )(using Show[P], Ordering[P]): Try[Unit] = {
      val used = SortedSet.from(origins.valuesIterator.map(_.path))
      val extra =
        declared.filterNot(input => used(input.path)).map(_.display).sorted
      if (extra.isEmpty) Success(())
      else
        Failure(
          CliException.Basic(
            s"unused direct interfaces: ${extra.mkString(", ")}"
          )
        )
    }
  }

  final private[bosatsu] case class SourceRequirements(
      member: PackageName,
      imports: List[PackageName],
      exposes: List[PackageName]
  )

  /** A direct edge authorizes a source import. An exported edge advertises a
    * provider to downstream groups. The sets may overlap. Neither role can be
    * recovered from the union of the reachable interfaces.
    */
  final private[bosatsu] case class InterfaceRoles[P](
      direct: SortedSet[P],
      exported: Option[SortedSet[P]]
  ) {
    def check(
        sources: List[SourceRequirements],
        declared: List[Input[P]],
        errorUnused: Boolean
    )(
        origins: PackageName => Map[PackageName, Input[P]]
    )(using Show[P], Ordering[P]): Try[Unit] = {
      val errors = mutable.LinkedHashSet.empty[String]
      val imported = mutable.TreeSet.empty[P]
      val exposed = mutable.TreeSet.empty[P]
      // Check every source edge, even if another path already visited
      // the same package through an exposure. Local members and Predef
      // have no external origin in the checked resolution.
      sources.foreach { source =>
        val providers = origins(source.member)
        source.imports.foreach { name =>
          providers.get(name).foreach { input =>
            if (!direct(input.path))
              errors +=
                s"${source.member.asString} imports ${name.asString} from implicit interface ${input.display}; add its provider to deps"
            imported += input.path
          }
        }
        exported.foreach { expected =>
          source.exposes.foreach { name =>
            providers.get(name).foreach { input =>
              if (!expected(input.path))
                errors +=
                  s"${source.member.asString} exposes ${name.asString} from ${input.display}; add its provider to exports"
              exposed += input.path
            }
          }
        }
      }
      def reportUnused(
          role: String,
          expected: SortedSet[P],
          used: mutable.TreeSet[P]
      ): Unit = {
        val extra = declared.collect {
          case input if expected(input.path) && !used(input.path) =>
            input.display
        }
        if (extra.nonEmpty)
          errors += s"unused $role interfaces: ${extra.sorted.mkString(", ")}"
      }
      if (errorUnused) reportUnused("direct", direct, imported)
      exported.foreach(reportUnused("exported", _, exposed))
      if (errors.isEmpty) Success(())
      else Failure(CliException.Basic(errors.mkString("\n")))
    }
  }

  final private[bosatsu] case class SelectedInterface[P](
      owner: PackageOwner,
      input: Input[P],
      entry: proto.Interface,
      root: Root
  )

  /** The checked external interfaces visible while inferring one source. Source
    * dependencies stay identified by member name so the compiler can obtain
    * their public API from its existing source DAG.
    */
  final private[bosatsu] case class MemberSelection[P](
      member: PackageName,
      interfaces: List[SelectedInterface[P]],
      sourceDependencies: List[PackageName],
      bindings: List[CheckedBinding[P]]
  )

  final private[bosatsu] case class ScopedResolution[P](
      members: Map[PackageName, MemberSelection[P]]
  ) {
    def checkUsed(
        declared: List[Input[P]]
    )(using Show[P], Ordering[P]): Try[Unit] = {
      val used = SortedSet.from(
        members.valuesIterator.flatMap(_.interfaces.iterator.map(_.input.path))
      )
      val extra = declared
        .filterNot(input => used.contains(input.path))
        .map(_.display)
        .sorted
      if (extra.isEmpty) Success(())
      else
        Failure(
          CliException.Basic(
            s"unused direct interfaces: ${extra.mkString(", ")}"
          )
        )
    }

    /** Bind only one member's checked interfaces, after its source providers
      * have been inferred. This preserves the existing Root decoder and its
      * kind/layout checks while allowing a foreign API to refer back to a
      * source member.
      */
    def bindMember(
        member: PackageName,
        sourceInterfaces: List[Package.Interface],
        builtinPredef: Boolean
    ): Try[List[Package.Interface]] = Try {
      val selected = members.getOrElse(
        member,
        throw CliException.Basic(
          s"missing scoped selection for ${member.asString}"
        )
      )
      val roots = selected.interfaces.map(_.root)
      val rootsByName = roots.iterator.map(root => root.name -> root).toMap
      val rootNames = rootsByName.keys.toList.sorted
      def dependencies(root: Root): List[PackageName] = root.dependencies
        .map { raw =>
          PackageName
            .parse(raw)
            .getOrElse(
              throw CliException
                .Basic(s"invalid package '$raw' in ${root.name.asString}")
            )
        }
        .filter(rootsByName.contains)
      val sorted =
        Toposort.sort(rootNames)(name => dependencies(rootsByName(name)))
      val layers = sorted.toSuccess.getOrElse {
        throw CliException.Basic(
          s"cyclic interface dependencies: ${sorted.loopNodes.map(_.asString).mkString(", ")}"
        )
      }
      val initial = sourceInterfaces.foldLeft(
        if (builtinPredef) implicitProviders
        else Map.empty[PackageName, PublicInterface]
      ) { (available, iface) =>
        available.updated(iface.name, new PublicInterface(canonical(iface)))
      }
      val bound =
        layers.iterator.flatMap(_.toList).foldLeft(initial) { (available, name) =>
          available.updated(name, rootsByName(name).bind(available))
        }
      selected.interfaces.map(iface => bound(iface.owner.packageName).iface)
    }
  }

  /** Resolve each source's imports and exposed API requirements using the
    * already checked caller-relative bindings. Only selected roots are decoded;
    * an unselected sibling in the same physical bundle is inert.
    */
  private[bosatsu] def planScoped[P: Show: Ordering](
      bundles: List[(Input[P], proto.Interfaces)],
      sources: List[SourceRequirements],
      checked: CheckedScopeMap[P],
      builtinPredef: Boolean
  ): Try[ScopedResolution[P]] = Try {
    val sourceNames = sources.iterator.map(_.member).toSet
    if (sources.size != sourceNames.size)
      throw CliException.Basic(
        "duplicate source member in scoped interface selection"
      )
    if (sourceNames != checked.scopeMap.members.toSet)
      throw CliException.Basic("scope-map members do not match source members")

    val roots = bundles.flatMap { case (input, bundle) =>
      val display = input.display
      bundle.interfaces.toList.map { entry =>
        val name = entry.strings
          .lift(entry.packageName - 1)
          .flatMap(PackageName.parse)
          .getOrElse(
            throw CliException.Basic(s"invalid root package name in $display")
          )
        (input, Root(name, display, entry))
      }
    }
    val rootOrdering =
      Ordering.Tuple2(using summon[Ordering[P]], summon[Ordering[PackageName]])
    val rootsByPathAndName = roots.foldLeft(
      SortedMap.empty[(P, PackageName), List[(Input[P], Root)]](using
        rootOrdering
      )
    ) { case (index, pair @ (input, root)) =>
      val key = (input.path, root.name)
      index.updated(key, pair :: index.getOrElse(key, Nil))
    }
    val requirements = sources.map { source =>
      source.member -> source.imports.distinct
    }
    val sourceExposures = sources.iterator.map { source =>
      source.member -> Some(source.exposes)
    }.toMap
    val closures = PackageBindings
      .resolveMemberClosures(
        requirements,
        checked,
        sourceExposures,
        builtinPredef,
        localPackages = sourceNames,
        // Exposures are resolved through the same checked public closure as
        // decoded packages; a direct member binding is needed only when no
        // imported provider already owns the exposed package.
        requiredExposures = sourceExposures.collect {
          case (member, Some(exposures)) => member -> exposures
        }
      )
      .fold(message => throw CliException.Basic(message), identity)

    PackageBindings
      .validateDependencyCycles(requirements, checked, closures)
      .fold(message => throw CliException.Basic(message), identity)

    val selectionOrder = Ordering.Tuple2(using
      summon[Ordering[P]],
      PackageBindings.packageOwnerOrdering
    )
    val verified =
      mutable.TreeMap.empty[(P, PackageOwner), SelectedInterface[P]](using
        selectionOrder
      )

    def external(
        binding: CheckedBinding[P],
        local: Boolean
    ): SelectedInterface[P] = {
      val owner = binding.owner
      val name = owner.packageName
      val file = binding.interface.getOrElse(
        throw CliException.Basic(s"missing interface path for ${name.asString}")
      )
      verified.getOrElseUpdate(
        (file.path, owner), {
          val (input, root) =
            rootsByPathAndName.getOrElse((file.path, name), Nil) match {
              case one :: Nil => one
              case Nil        =>
                val kind = if (local) "local signature" else "package"
                throw CliException.Basic(
                  s"unknown $kind ${name.asString}, missing interface: " +
                    binding.witnessPath.map(_.show).mkString(" -> ")
                )
              case many =>
                val kind = if (local) "local signature" else "interface"
                throw CliException.Basic(
                  s"ambiguous $kind ${name.asString} in " +
                    many.map(_._1.display).sorted.mkString(", ")
                )
            }
          if (!local) {
            // The checked closure already established this owner's public entry.
            // Compiler-provided Predef is implicit in the serialized signature.
            val exposures = checked.publicIndex
              .packages(owner)
              .exposures
              .keysIterator
              .filterNot(_.isPredef)
              .map(_.asString)
              .toList
              .sorted
            if (root.dependencies.distinct.sorted != exposures)
              throw CliException.Basic(
                s"signature exposure index disagrees for ${name.asString} in ${input.display}"
              )
          }
          SelectedInterface(owner, input, root.selectedEntry, root)
        }
      )
    }

    val members = sources.map { source =>
      val closure = closures(source.member)
      val selected = mutable.Map.empty[PackageName, SelectedInterface[P]]
      val sourceDependencies = mutable.Set.empty[PackageName]

      // The checked map establishes one signature path per owner and the
      // closure rejects competing owners for a visible package.
      closure.bindings.valuesIterator.foreach { binding =>
        binding.owner.scope match {
          case Scope.Member(provider) => sourceDependencies += provider
          case Scope.Predef           => ()
          case Scope.Local(_)         =>
            val _ = selected.getOrElseUpdate(
              binding.owner.packageName,
              external(binding, local = true)
            )
          case Scope.Library(_) =>
            val _ = selected.getOrElseUpdate(
              binding.owner.packageName,
              external(binding, local = false)
            )
        }
      }
      source.member -> MemberSelection(
        source.member,
        selected.values.toList.sortBy(_.owner.packageName),
        sourceDependencies.toList.sorted,
        closure.bindings.valuesIterator.toList
      )
    }.toMap
    ScopedResolution(members)
  }

  private[bosatsu] def plan[P: Show](
      bundles: List[(Input[P], proto.Interfaces)],
      sources: List[(PackageName, List[PackageName])],
      builtinPredef: Boolean
  ): Try[Resolution[P]] = Try {
    val providers = bundles
      .flatMap { case (file, bundle) =>
        val display = file.display
        bundle.interfaces.toList.map { entry =>
          val pn = entry.strings
            .lift(entry.packageName - 1)
            .flatMap(PackageName.parse)
            .getOrElse(
              throw CliException.Basic(s"invalid root package name in $display")
            )
          pn -> (file, Root(pn, display, entry))
        }
      }
      .groupMap(_._1)(_._2)
    val origins = mutable.Map.empty[PackageName, Input[P]]
    val locals = sources.toMap
    val active = mutable.Set.empty[PackageName]
    val stages = mutable.Map.empty[PackageName, Int]
    val rootsByStage = mutable.Map.empty[Int, mutable.ListBuffer[Root]]
    val sourcesByStage = mutable.Map.empty[Int, mutable.ListBuffer[PackageName]]
    sealed trait Work
    case class Visit(p: PackageName, path: List[PackageName]) extends Work
    case class Finish(
        p: PackageName,
        deps: List[PackageName],
        root: Option[Root]
    ) extends Work
    var todo: List[Work] = sources.map { case (p, _) => Visit(p, Nil) }
    while (todo.nonEmpty) {
      val head = todo.head
      todo = todo.tail
      head match {
        case Visit(p, path) if !stages.contains(p) =>
          val route = p :: path
          def display = {
            val chain = route.reverseIterator.map(_.asString).mkString(" -> ")
            val supplied = route.reverseIterator
              .flatMap { pn =>
                origins
                  .get(pn)
                  .map(input => s"${pn.asString} from ${input.display}")
              }
              .mkString(", ")
            if (supplied.isEmpty) chain else s"$chain [$supplied]"
          }
          if (!active.add(p))
            throw CliException.Basic(s"cyclic interface dependencies: $display")
          val (deps, root) = locals.get(p) match {
            case Some(ds) => (ds, None)
            case None     =>
              providers.get(p) match {
                case Some((input, r) :: Nil) =>
                  origins.update(p, input)
                  val ds = Try(r.dependencies.map { dep =>
                    PackageName
                      .parse(dep)
                      .getOrElse(
                        throw CliException.Basic(s"invalid package '$dep'")
                      )
                  }).recover { case e =>
                    throw CliException.Basic(
                      s"cannot decode $display in ${r.file}: ${e.getMessage}"
                    )
                  }.get
                  (ds, Some(r))
                case Some(rs) =>
                  throw CliException.Basic(
                    s"ambiguous interface $display in ${rs.map(_._1.display).sorted.mkString(", ")}"
                  )
                case None =>
                  throw CliException.Basic(
                    s"unknown package ${p.asString}, missing interface: $display"
                  )
              }
          }
          // Sources implicitly import Predef. Visit it first so its definitions
          // are available to decode files, including files with unindexed types.
          // A foreign interface that Predef itself exposes can bind first.
          val edges =
            if (builtinPredef) deps.filterNot(_.isPredef)
            else if (root.isEmpty && !p.isPredef)
              (PackageName.PredefName :: deps).distinct
            else deps
          todo = edges.map(Visit(_, route)) ::: Finish(p, edges, root) :: todo
        case Visit(_, _)           => ()
        case Finish(p, deps, root) =>
          val stage = deps.foldLeft(0) { (level, dep) =>
            val boundary = if (root.isDefined && locals.contains(dep)) 1 else 0
            level.max(stages(dep) + boundary)
          }
          root match {
            case Some(r) =>
              rootsByStage.getOrElseUpdate(stage, mutable.ListBuffer.empty) += r
            case None =>
              sourcesByStage.getOrElseUpdate(
                stage,
                mutable.ListBuffer.empty
              ) += p
          }
          stages.update(p, stage)
          val _ = active.remove(p)
      }
    }
    val ordered =
      (0 to stages.valuesIterator.maxOption.getOrElse(-1)).toList.map { i =>
        new Stage(
          rootsByStage.get(i).fold(List.empty[Root])(_.toList),
          sourcesByStage.get(i).fold(List.empty[PackageName])(_.toList)
        )
      }
    Resolution(ordered, origins.toMap)
  }
}
