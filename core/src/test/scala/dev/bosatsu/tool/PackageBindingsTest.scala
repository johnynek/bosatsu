package dev.bosatsu.tool

import cats.data.Chain
import dev.bosatsu.{Bytes, Json, MemoryMain, PackageName}
import dev.bosatsu.library.{LibraryIdentity, Name, Version}
import scala.collection.immutable.SortedMap

class PackageBindingsTest extends munit.FunSuite {
  private type ErrorOr[A] = Either[Throwable, A]
  private type Path = Chain[String]

  private val platform = MemoryMain[ErrorOr].platformIO
  private val libOne = Name("shared") -> version("1.0.0")
  private val libTwo = Name("shared") -> version("2.0.0")
  private val libApi = Name("api") -> version("1.0.0")

  private def version(text: String): Version =
    Version.parser.parseAll(text).toOption.get

  private def packageName(text: String): PackageName =
    PackageName.parse(text).get

  private def path(raw: String): Path =
    Chain.fromSeq(raw.split("/", -1).toIndexedSeq)

  private def identityJson(identity: LibraryIdentity): Json =
    Json.JObject(
      List(
        "name" -> Json.JString(identity._1.name),
        "version" -> Json.JString(identity._2.render)
      )
    )

  private def scopeJson(scope: PackageBindings.Scope): Json = scope match {
    case PackageBindings.Scope.Member(member) =>
      Json.JObject(
        List(
          "kind" -> Json.JString("member"),
          "package" -> Json.JString(member.asString)
        )
      )
    case PackageBindings.Scope.Local(name) =>
      Json.JObject(
        List(
          "kind" -> Json.JString("local-signature"),
          "package" -> Json.JString(name.asString)
        )
      )
    case PackageBindings.Scope.Library(identity) =>
      Json.JObject(
        List(
          "kind" -> Json.JString("library"),
          "identity" -> identityJson(identity)
        )
      )
    case PackageBindings.Scope.Predef =>
      Json.JObject(List("kind" -> Json.JString("predef")))
  }

  private def publicIndex(
      entries: List[
        (
            LibraryIdentity,
            String,
            List[(String, LibraryIdentity, List[LibraryIdentity])]
        )
      ]
  ): PackageBindings.PublicIndex =
    PackageBindings.indexFromPackages(
      entries.map { case (identity, name, exposures) =>
        val resolvedExposures = SortedMap.from(exposures.map {
          case (packageText, provider, witness) =>
            packageName(packageText) -> PackageBindings.PublicProvider
              .Library(provider, witness)
        })(using summon[Ordering[PackageName]])
        PackageBindings.PublicPackage(
          identity,
          packageName(name),
          resolvedExposures
        )
      },
      identities = Nil
    )

  private def apiIndex: PackageBindings.PublicIndex =
    PackageBindings.indexFromPackages(
      List(
        PackageBindings.PublicPackage(
          libApi,
          packageName("Api"),
          SortedMap.from(
            List(
              packageName("Types") -> PackageBindings.PublicProvider
                .Library(libOne, List(libApi, libOne))
            )
          )(using summon[Ordering[PackageName]])
        ),
        PackageBindings.PublicPackage(
          libOne,
          packageName("Types"),
          SortedMap.empty(using summon[Ordering[PackageName]])
        )
      ),
      identities = Nil
    )

  private def importJson(
      identity: LibraryIdentity,
      signature: String
  ): Json = Json.JObject(
    List(
      "identity" -> identityJson(identity),
      "signature_path" -> Json.JString(signature),
      "exposures_path" -> Json.JString("public-index.json")
    )
  )

  private def dependencyJson(
      from: PackageBindings.Scope,
      packageText: String,
      to: PackageBindings.Scope
  ): Json = Json.JObject(
    List(
      "from" -> scopeJson(from),
      "package" -> Json.JString(packageText),
      "to" -> scopeJson(to)
    )
  )

  private def bindingJson(
      referrer: PackageBindings.Scope,
      packageText: String,
      provider: PackageBindings.Scope,
      interface: Option[String]
  ): Json = Json.JObject(
    List(
      "referrer" -> scopeJson(referrer),
      "package" -> Json.JString(packageText),
      "provider" -> scopeJson(provider),
      "interface_path" -> interface.fold[Json](Json.JNull)(Json.JString(_))
    )
  )

  private def scopeMapJson(
      members: List[String],
      dependencies: List[Json],
      imports: List[Json],
      bindings: List[Json]
  ): Json = Json.JObject(
    List(
      "schema_version" -> Json.JNumberStr("1"),
      "members" -> Json.JArray(members.map(Json.JString(_)).toVector),
      "dependencies" -> Json.JArray(dependencies.toVector),
      "imports" -> Json.JArray(imports.toVector),
      "bindings" -> Json.JArray(bindings.toVector)
    )
  )

  private def state(
      scopeMap: Json,
      index: PackageBindings.PublicIndex
  ): MemoryMain.State = {
    val files = List(
      "scope-map.json" -> scopeMap.render,
      "public-index.json" -> index.toJson.render
    )
    files.foldLeft(MemoryMain.State.empty) { case (current, (file, contents)) =>
      current
        .withFile(
          path(file),
          MemoryMain.FileContent.Bytes(Bytes.fromUTF8String(contents))
        )
        .get
    }
  }

  private def read(
      scopeMap: Json,
      index: PackageBindings.PublicIndex,
      directInterfaces: List[String]
  ): ErrorOr[PackageBindings.ScopeMap[Path]] =
    PackageBindings
      .read(platform, path("scope-map.json"), directInterfaces.map(path))
      .runA(state(scopeMap, index))

  private val app = PackageBindings.Scope.Member(packageName("App"))
  private val apiScope = PackageBindings.Scope.Library(libApi)
  private val typesScope = PackageBindings.Scope.Library(libOne)

  private def apiScopeMap(
      importOrder: List[Int],
      bindingOrder: List[Int]
  ): Json = {
    val dependencies = List(dependencyJson(app, "Api", apiScope))
    val imports =
      List(importJson(libApi, "api.sig"), importJson(libOne, "types.sig"))
    val bindings = List(
      bindingJson(app, "Api", apiScope, Some("api.sig")),
      bindingJson(app, "Types", typesScope, Some("types.sig")),
      bindingJson(apiScope, "Types", typesScope, Some("types.sig"))
    )
    scopeMapJson(
      List("App"),
      dependencies,
      importOrder.map(imports(_)),
      bindingOrder.map(bindings(_))
    )
  }

  test("inspection records drive checked bindings and witness paths") {
    val index = apiIndex
    val parsed = read(
      apiScopeMap(importOrder = List(0, 1), bindingOrder = List(0, 1, 2)),
      index,
      List("api.sig", "types.sig")
    ).toOption.get
    val checked = PackageBindings
      .validateAgainstInspection(
        parsed,
        index,
        parsed.dependencies,
        memberExposures = Map.empty,
        localInterfaces = Nil
      )
      .fold(error => fail(error), identity)

    val apiKey = PackageBindings.BindingKey(app, packageName("Api"))
    val typesKey = PackageBindings.BindingKey(app, packageName("Types"))
    val importedTypesKey =
      PackageBindings.BindingKey(apiScope, packageName("Types"))
    assertEquals(parsed.publicIndex.toJson.render, index.toJson.render)
    assertEquals(checked.bindings(apiKey).owner.scope, apiScope)
    assertEquals(checked.bindings(typesKey).owner.scope, typesScope)
    assertEquals(checked.bindings(importedTypesKey).owner.scope, typesScope)
    assertEquals(
      checked.bindings(typesKey).witnessPath,
      Vector(app, apiScope, typesScope)
    )
    assertNotEquals(
      parsed.imports(libApi).signature.path,
      parsed.imports(libOne).signature.path
    )

    val mismatch = PackageBindings
      .validateAgainstInspection(
        parsed,
        index,
        Nil,
        memberExposures = Map.empty,
        localInterfaces = Nil
      )
      .left
      .toOption
      .get
    assert(
      mismatch.contains("do not match source-derived dependencies"),
      mismatch
    )
  }

  test("declaration order does not affect canonical scope bindings") {
    val index = apiIndex
    val direct = List("api.sig", "types.sig")
    val baseline = {
      val parsed = read(
        apiScopeMap(importOrder = List(0, 1), bindingOrder = List(0, 1, 2)),
        index,
        direct
      ).toOption.get
      PackageBindings
        .validateAgainstInspection(
          parsed,
          index,
          parsed.dependencies,
          memberExposures = Map.empty,
          localInterfaces = Nil
        )
        .toOption
        .get
        .bindings
        .toList
    }
    val importsOrders = List(List(0, 1), List(1, 0))
    val bindingOrders = List(0, 1, 2).permutations.toList

    importsOrders.foreach { importOrder =>
      bindingOrders.foreach { bindingOrder =>
        val parsed = read(
          apiScopeMap(importOrder, bindingOrder),
          index,
          direct
        ).toOption.get
        val checked = PackageBindings
          .validateAgainstInspection(
            parsed,
            index,
            parsed.dependencies,
            memberExposures = Map.empty,
            localInterfaces = Nil
          )
          .toOption
          .get
        assertEquals(checked.bindings.toList, baseline)
      }
    }
  }

  test(
    "same package from two exact releases remains legal for disjoint members"
  ) {
    val packageText = "Shared/Api"
    val index = publicIndex(
      List(
        (libOne, packageText, Nil),
        (libTwo, packageText, Nil)
      )
    )
    val first = PackageBindings.Scope.Member(packageName("Left"))
    val second = PackageBindings.Scope.Member(packageName("Right"))
    val scopeMap = scopeMapJson(
      List("Left", "Right"),
      List(
        dependencyJson(
          first,
          packageText,
          PackageBindings.Scope.Library(libOne)
        ),
        dependencyJson(
          second,
          packageText,
          PackageBindings.Scope.Library(libTwo)
        )
      ),
      List(
        importJson(libOne, "shared-v1.sig"),
        importJson(libTwo, "shared-v2.sig")
      ),
      List(
        bindingJson(
          first,
          packageText,
          PackageBindings.Scope.Library(libOne),
          Some("shared-v1.sig")
        ),
        bindingJson(
          second,
          packageText,
          PackageBindings.Scope.Library(libTwo),
          Some("shared-v2.sig")
        )
      )
    )
    val parsed =
      read(scopeMap, index, List("shared-v1.sig", "shared-v2.sig")).toOption.get
    val checked = PackageBindings
      .validateAgainstInspection(
        parsed,
        index,
        parsed.dependencies,
        memberExposures = Map.empty,
        localInterfaces = Nil
      )
      .fold(error => fail(error), identity)

    assertEquals(checked.bindings.size, 2)
    assertEquals(
      checked
        .bindings(PackageBindings.BindingKey(first, packageName(packageText)))
        .owner
        .scope,
      PackageBindings.Scope.Library(libOne)
    )
    assertEquals(
      checked
        .bindings(PackageBindings.BindingKey(second, packageName(packageText)))
        .owner
        .scope,
      PackageBindings.Scope.Library(libTwo)
    )
  }

  test(
    "an imported scope with no exported packages is checked against inspection identities"
  ) {
    val scopeMap = scopeMapJson(
      List("App"),
      Nil,
      List(importJson(libOne, "empty.sig")),
      Nil
    )
    val parsed = read(
      scopeMap,
      PackageBindings.indexFromPackages(Nil, identities = Nil),
      List("empty.sig")
    ).toOption.get
    val inspected = PackageBindings.indexFromPackages(Nil, List(libOne))
    val checked = PackageBindings
      .validateAgainstInspection(
        parsed,
        inspected,
        Nil,
        memberExposures = Map.empty,
        localInterfaces = Nil
      )
      .fold(error => fail(error), identity)

    assert(checked.publicIndex.identities.contains(libOne))
    val missing = PackageBindings
      .validateAgainstInspection(
        parsed,
        PackageBindings.indexFromPackages(Nil, identities = Nil),
        Nil,
        memberExposures = Map.empty,
        localInterfaces = Nil
      )
      .left
      .toOption
      .get
    assert(missing.contains("imported scope is missing"), missing)
  }

  test(
    "local source members can provide package bindings without an interface file"
  ) {
    val consumer = PackageBindings.Scope.Member(packageName("Consumer"))
    val provider = PackageBindings.Scope.Member(packageName("Provider"))
    val scopeMap = scopeMapJson(
      List("Consumer", "Provider"),
      List(dependencyJson(consumer, "Provider", provider)),
      Nil,
      List(bindingJson(consumer, "Provider", provider, None))
    )
    val parsed = read(
      scopeMap,
      PackageBindings.indexFromPackages(Nil, identities = Nil),
      Nil
    ).toOption.get
    val checked = PackageBindings
      .validateAgainstInspection(
        parsed,
        PackageBindings.indexFromPackages(Nil, identities = Nil),
        parsed.dependencies,
        memberExposures = Map.empty,
        localInterfaces = Nil
      )
      .fold(error => fail(error), identity)
    val key = PackageBindings.BindingKey(consumer, packageName("Provider"))

    assertEquals(checked.bindings(key).owner.scope, provider)
    assertEquals(checked.bindings(key).interface, None)
  }

  test(
    "closure resolution requires declared roots even when the binding list is empty"
  ) {
    val packageApi = packageName("Api")
    val scopeMap = scopeMapJson(
      List("App"),
      List(dependencyJson(app, "Api", apiScope)),
      List(importJson(libApi, "api.sig"), importJson(libOne, "types.sig")),
      Nil
    )
    val parsed =
      read(scopeMap, apiIndex, List("api.sig", "types.sig")).toOption.get
    val checked = PackageBindings
      .validateAgainstInspection(
        parsed,
        apiIndex,
        parsed.dependencies,
        memberExposures = Map.empty,
        localInterfaces = Nil
      )
      .fold(error => fail(error), identity)

    val closure = PackageBindings.resolveMemberClosures(
      List(packageName("App") -> List(packageApi)),
      checked,
      Map(packageName("App") -> Some(Nil)),
      builtinPredef = true,
      localPackages = Set.empty,
      requiredExposures = Map.empty
    )
    assert(
      closure.left.toOption.get.contains("missing interface binding for Api")
    )
  }

  test(
    "wide shared local signatures retain all incoming bindings and expand the shared owner once"
  ) {
    import PackageBindings._
    import scala.collection.immutable.SortedSet
    import dev.bosatsu.library.libraryIdentityOrdering

    val width = 1300
    val member = packageName("Client")
    val hub = packageName("Local/Hub")
    val arms = (0 until width).toList.map(i => packageName(s"Local/Arm$i"))
    val leaves = (0 until width).toList.map(i => packageName(s"Local/Leaf$i"))
    val file = InterfaceSource("fan.sig", None)
    val index = indexFromPackages(Nil, Nil)
    val scope = ScopeMap[String](
      SortedSet(member),
      Nil,
      SortedMap.empty(using libraryIdentityOrdering),
      index,
      SortedSet(file.path),
      SortedMap.empty(using bindingKeyOrdering)
    )
    def binding(referrer: Scope, name: PackageName) = {
      val key = BindingKey(referrer, name)
      val owner = PackageOwner(Scope.Local(name), name)
      key -> CheckedBinding(
        key,
        owner,
        Some(file),
        Vector(referrer, owner.scope)
      )
    }
    val bindings = arms.map(binding(Scope.Member(member), _)) :::
      arms.map(arm => binding(Scope.Local(arm), hub)) ::: leaves.map(
        binding(Scope.Local(hub), _)
      )
    val roots = arms.map(_ -> List(hub)).toMap.updated(hub, leaves)
    val checked = CheckedScopeMap(
      scope,
      index,
      SortedMap.from(bindings)(using bindingKeyOrdering),
      roots
    )
    val closure = resolveMemberClosures(
      List(member -> arms),
      checked,
      Map(member -> Some(Nil)),
      true,
      Set(member),
      Map.empty
    ).fold(error => fail(error), identity)(member)
    assertEquals(closure.bindings.size, 3 * width)
    assertEquals(closure.owners.size, 2 * width + 1)
    assertEquals(
      closure.bindings(BindingKey(Scope.Local(arms.last), hub)).witnessPath,
      Vector[Scope](
        Scope.Member(member),
        Scope.Local(arms.last),
        Scope.Local(hub)
      )
    )
    assertEquals(
      closure.bindings(BindingKey(Scope.Local(hub), leaves.head)).witnessPath,
      Vector[Scope](
        Scope.Member(member),
        Scope.Local(arms.head),
        Scope.Local(hub),
        Scope.Local(leaves.head)
      )
    )
  }

  test(
    "successive local diamonds retain the first breadth-first witness at each join"
  ) {
    import PackageBindings._
    import scala.collection.immutable.SortedSet
    val depth = 256
    val client = packageName("Client")
    val sets = Vector.tabulate(depth)(i =>
      (packageName(s"A$i"), packageName(s"Z$i"), packageName(s"Join$i"))
    )
    val first = List(sets.head._1, sets.head._2)
    val exposures = sets.zipWithIndex.flatMap { case ((left, right, join), i) =>
      val next =
        sets.lift(i + 1).toList.flatMap { case (a, z, _) => List(z, a) }
      List(left -> List(join), right -> List(join), join -> next)
    }.toMap
    val file = InterfaceSource("all.sig", None)
    val index = indexFromPackages(Nil, Nil)
    val scope = ScopeMap[String](
      SortedSet(client),
      Nil,
      SortedMap.empty(using dev.bosatsu.library.libraryIdentityOrdering),
      index,
      SortedSet(file.path),
      SortedMap.empty(using bindingKeyOrdering)
    )
    def edges(from: Scope, names: List[PackageName]) = names.map { name =>
      val key = BindingKey(from, name)
      val to = Scope.Local(name)
      key -> CheckedBinding(
        key,
        PackageOwner(to, name),
        Some(file),
        Vector(from, to)
      )
    }
    val member = Scope.Member(client)
    // The direct path to the last join wins even though a longer path starts
    // with a lexicographically earlier scope.
    val direct = first :+ sets.last._3
    val all = edges(member, direct) ::: exposures.toList.flatMap {
      case (from, names) =>
        edges(Scope.Local(from), names)
    }
    val checked = CheckedScopeMap(
      scope,
      index,
      SortedMap.from(all)(using bindingKeyOrdering),
      exposures.view.mapValues(_.sorted).toMap
    )
    def resolve(roots: List[PackageName]) = resolveMemberClosures(
      List(client -> roots),
      checked,
      Map.empty,
      true,
      Set(client),
      Map.empty
    ).fold(fail(_), identity)(client)
    val closure = resolve(direct.reverse)
    val end = sets.last._3
    assertEquals(
      closure.bindings(BindingKey(member, end)).witnessPath,
      Vector[Scope](member, Scope.Local(end))
    )
    val expected = Vector[Scope](member) ++ sets.init.flatMap {
      case (left, _, join) =>
        Vector(Scope.Local(left), Scope.Local(join))
    }
    val penultimate = sets(depth - 2)._3
    assertEquals(
      closure
        .bindings(BindingKey(Scope.Local(sets(depth - 2)._1), penultimate))
        .witnessPath,
      expected
    )
    assertEquals(
      resolve(direct).bindings.valuesIterator.map(_.witnessPath).toList,
      closure.bindings.valuesIterator.map(_.witnessPath).toList
    )

    // Force a conflict after both routes to the last join have been visited.
    val trap = packageName("Trap")
    val other = Scope.Library(libApi)
    val lastArm = sets.last._1
    val collision = BindingKey(Scope.Local(trap), end)
    val withCollision = checked.copy(
      bindings = checked.bindings ++ edges(Scope.Local(lastArm), List(trap)) +
        (collision -> CheckedBinding(
          collision,
          PackageOwner(other, end),
          Some(file),
          Vector(collision.referrer, other)
        )),
      localExposures = checked.localExposures
        .updated(lastArm, List(end, trap))
        .updated(trap, List(end))
    )
    val conflict = resolveMemberClosures(
      List(client -> direct),
      withCollision,
      Map.empty,
      true,
      Set(client),
      Map.empty
    ).swap.toOption.get
    assert(
      conflict.contains(
        s"via member Client -> local signature ${end.asString} and "
      ),
      conflict
    )
  }

  test(
    "duplicate keys, unknown scopes, and undeclared interfaces are rejected"
  ) {
    val index = apiIndex
    val duplicate = scopeMapJson(
      List("App"),
      List(dependencyJson(app, "Api", apiScope)),
      List(importJson(libApi, "api.sig"), importJson(libOne, "types.sig")),
      List(
        bindingJson(app, "Api", apiScope, Some("api.sig")),
        bindingJson(app, "Api", apiScope, Some("api.sig"))
      )
    )
    val duplicateError =
      read(duplicate, index, List("api.sig", "types.sig")).left.toOption
        .map(_.getMessage)
        .getOrElse("")
    assert(duplicateError.contains("duplicate binding key"), duplicateError)

    val unknown = scopeMapJson(
      List("App"),
      List(dependencyJson(app, "Api", apiScope)),
      List(importJson(libApi, "api.sig"), importJson(libOne, "types.sig")),
      List(
        bindingJson(
          PackageBindings.Scope.Member(packageName("Missing")),
          "Api",
          apiScope,
          Some("api.sig")
        )
      )
    )
    val unknownError =
      read(unknown, index, List("api.sig", "types.sig")).left.toOption
        .map(_.getMessage)
        .getOrElse("")
    assert(unknownError.contains("unknown binding referrer"), unknownError)

    val missingProvider = PackageBindings.Scope.Member(packageName("Missing"))
    val unknownProvider = scopeMapJson(
      List("App"),
      Nil,
      Nil,
      List(bindingJson(app, "Missing", missingProvider, None))
    )
    val providerError = read(
      unknownProvider,
      PackageBindings.indexFromPackages(Nil, identities = Nil),
      Nil
    ).left.toOption.map(_.getMessage).getOrElse("")
    assert(providerError.contains("unknown binding provider"), providerError)

    val undeclared = read(
      apiScopeMap(importOrder = List(0, 1), bindingOrder = List(0, 1, 2)),
      index,
      List("api.sig")
    ).left.toOption
      .map(_.getMessage)
      .getOrElse("")
    assert(
      undeclared.contains("not in the declared interface inputs"),
      undeclared
    )
  }

  test(
    "scope maps bind each provider kind to its declared package and interface path"
  ) {
    import PackageBindings.Scope
    val predef = PackageName.PredefName.asString
    val local = Scope.Local(packageName("Api"))
    val imports =
      List(importJson(libApi, "api.sig"), importJson(libOne, "types.sig"))
    def check(
        bindings: List[Json],
        deps: List[Json] = Nil,
        members: List[String] = List("App")
    ) =
      read(
        scopeMapJson(members, deps, imports, bindings),
        apiIndex,
        List("api.sig", "types.sig")
      )
    val invalid = List(
      bindingJson(app, "Api", apiScope, None) -> "requires interface_path",
      bindingJson(
        app,
        "Api",
        apiScope,
        Some("types.sig")
      ) -> "does not match provider",
      bindingJson(
        app,
        "Other",
        apiScope,
        Some("api.sig")
      ) -> "does not own package Other",
      bindingJson(app, "Other", app, None) -> "does not own Other",
      bindingJson(app, "Api", local, None) -> "requires interface_path",
      bindingJson(app, "Other", local, Some("api.sig")) -> "does not own Other",
      bindingJson(
        app,
        "Api",
        local,
        Some("other.sig")
      ) -> "not in the declared interface inputs",
      bindingJson(
        app,
        "Other",
        Scope.Predef,
        None
      ) -> "Predef can only provide",
      bindingJson(
        Scope.Predef,
        predef,
        Scope.Predef,
        None
      ) -> "Predef cannot be a binding referrer"
    )
    invalid.foreach { case (binding, message) =>
      val error = check(List(binding)).swap.toOption.get.getMessage
      assert(error.contains(message), error)
    }
    List(
      Json.JNull -> "expected scope identity object",
      Json.JObject(
        List("kind" -> Json.JString("unknown"))
      ) -> "unknown scope kind"
    ).foreach { case (raw, message) =>
      val binding = Json.JObject(
        List(
          "referrer" -> raw,
          "provider" -> scopeJson(app),
          "package" -> Json.JString("App")
        )
      )
      assert(
        check(List(binding)).swap.toOption.get.getMessage.contains(message)
      )
    }
    val predefEdge = dependencyJson(app, predef, Scope.Predef)
    val parsed = check(
      List(bindingJson(app, predef, Scope.Predef, None)),
      List(predefEdge)
    ).toOption.get
    val checked = PackageBindings
      .validateAgainstInspection(
        parsed,
        apiIndex,
        parsed.dependencies,
        Map(packageName("App") -> Some(Nil)),
        Nil
      )
      .fold(fail(_), identity)
    val requirements = List(packageName("App") -> List(PackageName.PredefName))
    def close(builtin: Boolean) = PackageBindings.resolveMemberClosures(
      requirements,
      checked,
      Map.empty,
      builtin,
      Set.empty,
      Map.empty
    )
    assert(close(false).swap.toOption.get.contains("requires builtin Predef"))
    val closures = close(true).fold(fail(_), identity)
    assert(
      PackageBindings
        .validateDependencyCycles(requirements, checked, closures)
        .isRight
    )
    val badDeps = List(
      List(
        dependencyJson(local, "Api", apiScope)
      ) -> "invalid scope dependency",
      List(
        dependencyJson(app, "Other", Scope.Predef)
      ) -> "invalid scope dependency",
      List(predefEdge, predefEdge) -> "duplicate scope dependency edge"
    )
    badDeps.foreach { case (deps, message) =>
      assert(check(Nil, deps).swap.toOption.get.getMessage.contains(message))
    }
    assert(
      check(Nil, Nil, List("App", "App")).swap.toOption.get.getMessage
        .contains("duplicate local member")
    )
  }

  test(
    "public index reader validates provider identities, exposure paths and duplicates"
  ) {
    def exposure(provider: Json, witness: LibraryIdentity*) = Json.JObject(
      List(
        "package" -> Json.JString("Types"),
        "provider" -> provider,
        "witness_path" -> Json.JArray(witness.map(identityJson).toVector)
      )
    )
    def pkg(owner: LibraryIdentity, exposures: Json*) = Json.JObject(
      List(
        "library" -> identityJson(libApi),
        "package" -> Json.JString("Api"),
        "owner" -> identityJson(owner),
        "exposes" -> Json.JArray(exposures.toVector)
      )
    )
    def indexError(packages: List[Json]): String = {
      val index = Json.JObject(
        List(
          "schema_version" -> Json.JNumberStr("1"),
          "packages" -> Json.JArray(packages.toVector)
        )
      )
      val scope =
        scopeMapJson(List("App"), Nil, List(importJson(libApi, "api.sig")), Nil)
      val data = state(scope, apiIndex)
        .withFile(
          path("public-index.json"),
          MemoryMain.FileContent.Bytes(Bytes.fromUTF8String(index.render))
        )
        .get
      PackageBindings
        .read(platform, path("scope-map.json"), List(path("api.sig")))
        .runA(data)
        .swap
        .toOption
        .get
        .getMessage
    }
    val provider = identityJson(libOne)
    val valid = exposure(provider, libApi, libOne)
    val invalidProviders = List(
      Json.JNull -> "expected public provider object",
      Json.JObject(
        List("kind" -> Json.JNumberStr("1"))
      ) -> "expected public provider kind string",
      Json.JObject(
        List("kind" -> Json.JString("other"))
      ) -> "unknown public provider kind",
      Json.JObject(
        List(
          "kind" -> Json.JString("compiler"),
          "name" -> Json.JString("Other")
        )
      ) ->
        "invalid compiler provider"
    )
    invalidProviders.foreach { case (value, message) =>
      val error = indexError(List(pkg(libApi, exposure(value))))
      assert(error.contains(message), error)
    }
    List(
      List(pkg(libApi, exposure(provider, libOne))) -> "invalid witness path",
      List(pkg(libApi, exposure(provider, libApi))) -> "invalid witness path",
      List(pkg(libApi, valid, valid)) -> "duplicate exposure",
      List(pkg(libOne)) -> "public package owner does not match",
      List(pkg(libApi), pkg(libApi)) -> "duplicate public package",
      List(pkg(libApi, valid)) -> "points to missing provider"
    ).foreach { case (packages, message) =>
      val error = indexError(packages)
      assert(error.contains(message), error)
    }
  }

  test(
    "a source wrapper exposes only providers reachable through its public dependencies"
  ) {
    import PackageBindings.{
      BindingKey,
      Scope,
      resolveMemberClosures,
      validateAgainstInspection
    }
    val wrapperName = packageName("Wrapper")
    val wrapper = Scope.Member(wrapperName)
    val api = packageName("Api")
    val first = Scope.Library(libOne)
    val other = Scope.Library(libTwo)
    val index = publicIndex(List((libOne, "Api", Nil), (libTwo, "Api", Nil)))
    val imports =
      List(importJson(libOne, "one.sig"), importJson(libTwo, "two.sig"))
    val deps = List(
      dependencyJson(app, "Wrapper", wrapper),
      dependencyJson(wrapper, "Api", first)
    )
    val exposures = Map(wrapperName -> Some(List(api)))
    def resolve(
        provider: Scope,
        file: String,
        visible: Map[PackageName, Option[List[PackageName]]]
    ) = {
      val bindings = List(
        bindingJson(app, "Wrapper", wrapper, None),
        bindingJson(wrapper, "Api", first, Some("one.sig")),
        bindingJson(app, "Api", provider, Some(file))
      )
      val parsed = read(
        scopeMapJson(List("App", "Wrapper"), deps, imports, bindings),
        index,
        List("one.sig", "two.sig")
      ).toOption.get
      validateAgainstInspection(
        parsed,
        index,
        parsed.dependencies,
        visible,
        Nil
      )
    }
    val checked = resolve(first, "one.sig", exposures).fold(fail(_), identity)
    assertEquals(
      checked.bindings(BindingKey(app, api)).witnessPath,
      Vector(app, wrapper, first)
    )
    val hidden =
      resolve(first, "one.sig", Map(wrapperName -> Some(Nil))).swap.toOption.get
    assert(hidden.contains("no public dependency path"), hidden)
    val wrong = resolve(other, "two.sig", exposures).swap.toOption.get
    assert(wrong.contains("but the public dependency path selects"), wrong)
    val collision = resolveMemberClosures(
      List(packageName("App") -> List(wrapperName)),
      checked,
      exposures,
      true,
      Set(api),
      Map.empty
    ).swap.toOption.get
    assert(collision.contains("also claims local package Api"), collision)
  }

  test("closed source cycles report a real caller-relative cycle") {
    import PackageBindings.{
      Scope,
      indexFromPackages,
      resolveMemberClosures,
      validateAgainstInspection,
      validateDependencyCycles
    }
    val a = packageName("A")
    val b = packageName("B")
    val sa = Scope.Member(a)
    val sb = Scope.Member(b)
    val index = indexFromPackages(Nil, Nil)
    val raw = scopeMapJson(
      List("A", "B"),
      List(dependencyJson(sa, "B", sb), dependencyJson(sb, "A", sa)),
      Nil,
      List(bindingJson(sa, "B", sb, None), bindingJson(sb, "A", sa, None))
    )
    val parsed = read(raw, index, Nil).toOption.get
    val exposed = Map(a -> Some(Nil), b -> Some(Nil))
    val checked = validateAgainstInspection(
      parsed,
      index,
      parsed.dependencies,
      exposed,
      Nil
    ).fold(fail(_), identity)
    val requirements = List(a -> List(b), b -> List(a))
    val closures = resolveMemberClosures(
      requirements,
      checked,
      exposed,
      true,
      Set(a, b),
      Map.empty
    )
      .fold(fail(_), identity)
    val error = validateDependencyCycles(
      requirements,
      checked,
      closures
    ).swap.toOption.get
    assertEquals(
      error,
      "circular package dependency: member A:A -> member B:B -> member A:A"
    )
  }

  test(
    "overlapping public index files coalesce agreeing owners and reject conflicting records"
  ) {
    val secondImport = Json.JObject(
      List(
        "identity" -> identityJson(libOne),
        "signature_path" -> Json.JString("types.sig"),
        "exposures_path" -> Json.JString("other-index.json")
      )
    )
    val scope = scopeMapJson(
      List("App"),
      Nil,
      List(importJson(libApi, "api.sig"), secondImport),
      Nil
    )
    def load(second: PackageBindings.PublicIndex) = {
      val data = state(scope, apiIndex)
        .withFile(
          path("other-index.json"),
          MemoryMain.FileContent
            .Bytes(Bytes.fromUTF8String(second.toJson.render))
        )
        .get
      PackageBindings
        .read(
          platform,
          path("scope-map.json"),
          List(path("api.sig"), path("types.sig"))
        )
        .runA(data)
    }
    assertEquals(
      load(apiIndex).toOption.get.publicIndex.packages.keys.toList,
      apiIndex.packages.keys.toList
    )
    val different = publicIndex(List((libApi, "Api", Nil)))
    assert(
      load(different).swap.toOption.get.getMessage
        .contains("conflicting public index records")
    )
    val duplicate =
      scopeMapJson(List("App"), Nil, List(secondImport, secondImport), Nil)
    assert(
      read(duplicate, apiIndex, List("types.sig")).swap.toOption.get.getMessage
        .contains("duplicate imported scope")
    )
  }

  test("invalid exact library versions are rejected while reading scope maps") {
    val invalidIdentity = Json.JObject(
      List(
        "name" -> Json.JString("shared"),
        "version" -> Json.JString("not-a-version")
      )
    )
    val invalidImport = Json.JObject(
      List(
        "identity" -> invalidIdentity,
        "signature_path" -> Json.JString("shared.sig"),
        "exposures_path" -> Json.JString("public-index.json")
      )
    )
    val scopeMap = scopeMapJson(List("App"), Nil, List(invalidImport), Nil)
    val error = read(
      scopeMap,
      PackageBindings.indexFromPackages(Nil, identities = Nil),
      List("shared.sig")
    ).left.toOption.get.getMessage

    assert(error.contains("couldn't parse semver"), error)
  }

  test("scope maps reject unknown import and scope fields") {
    val index = apiIndex
    def readError(scopeMap: Json): String =
      read(
        scopeMap,
        index,
        List("api.sig", "types.sig")
      ).left.toOption.get.getMessage
    val labeledImport = Json.JObject(
      List(
        "identity" -> identityJson(libApi),
        "signature_path" -> Json.JString("api.sig"),
        "exposures_path" -> Json.JString("public-index.json"),
        "label" -> Json.JString("//imports:api")
      )
    )
    val labeled = scopeMapJson(List("App"), Nil, List(labeledImport), Nil)
    val labelError = readError(labeled)
    assert(
      labelError.contains("unknown imported scope fields: label"),
      labelError
    )

    val oldMember = Json.JObject(
      List(
        "kind" -> Json.JString("member"),
        "member" -> Json.JString("App")
      )
    )
    val oldScope = scopeMapJson(
      List("App"),
      List(
        Json.JObject(
          List(
            "from" -> oldMember,
            "package" -> Json.JString("Api"),
            "to" -> scopeJson(apiScope)
          )
        )
      ),
      Nil,
      Nil
    )
    val scopeError = readError(oldScope)
    assert(
      scopeError.contains("unknown member scope fields: member"),
      scopeError
    )
  }

  test(
    "forged provider edges are rejected against the inspected public index"
  ) {
    val libThree = Name("other") -> version("1.0.0")
    val forged = publicIndex(
      List(
        (libApi, "Api", List(("Types", libThree, List(libApi, libThree)))),
        (libOne, "Types", Nil),
        (libThree, "Types", Nil)
      )
    )
    val scopeMap = scopeMapJson(
      List("App"),
      List(dependencyJson(app, "Api", apiScope)),
      List(
        importJson(libApi, "api.sig"),
        importJson(libOne, "types.sig"),
        importJson(libThree, "other.sig")
      ),
      List(
        bindingJson(app, "Api", apiScope, Some("api.sig")),
        bindingJson(
          app,
          "Types",
          PackageBindings.Scope.Library(libThree),
          Some("other.sig")
        )
      )
    )
    val parsed = read(
      scopeMap,
      forged,
      List("api.sig", "types.sig", "other.sig")
    ).toOption.get
    val error = PackageBindings
      .validateAgainstInspection(
        parsed,
        apiIndex,
        parsed.dependencies,
        memberExposures = Map.empty,
        localInterfaces = Nil
      )
      .left
      .toOption
      .get

    assert(error.contains("does not match the inspected library index"), error)
  }

  test(
    "conflicting providers in one member are rejected even with different releases"
  ) {
    val api = "Shared/Api"
    val index = publicIndex(List((libOne, api, Nil), (libTwo, api, Nil)))
    val left = PackageBindings.Scope.Library(libOne)
    val right = PackageBindings.Scope.Library(libTwo)
    val scopeMap = scopeMapJson(
      List("App"),
      List(
        dependencyJson(app, api, left),
        dependencyJson(app, api, right)
      ),
      List(importJson(libOne, "v1.sig"), importJson(libTwo, "v2.sig")),
      List(bindingJson(app, api, left, Some("v1.sig")))
    )
    val parsed = read(scopeMap, index, List("v1.sig", "v2.sig")).toOption.get
    val error = PackageBindings
      .validateAgainstInspection(
        parsed,
        index,
        parsed.dependencies,
        memberExposures = Map.empty,
        localInterfaces = Nil
      )
      .left
      .toOption
      .get

    assert(error.contains("ambiguous providers"), error)
    assert(
      error.contains(
        "library shared@1.0.0:Shared/Api via member App -> library shared@1.0.0"
      ),
      error
    )
    assert(
      error.contains(
        "library shared@2.0.0:Shared/Api via member App -> library shared@2.0.0"
      ),
      error
    )
  }
}
