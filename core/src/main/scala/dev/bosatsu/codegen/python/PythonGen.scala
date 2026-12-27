package dev.bosatsu.codegen.python

import dev.bosatsu.matchless.Expr.{flattenApp2, isIdentity}
import dev.bosatsu.matchless
import cats.{Monad, Order}
import cats.data.{NonEmptyList, State}
import cats.parse.{Parser => P}
import dev.bosatsu.{
  Package,
  PackageName,
  Identifier,
  InSetCompiler,
  Lit,
  Par,
  Parser,
  PredefImpl,
  PredefName,
  PredefNames,
  ReservedPackage
}
import dev.bosatsu.codegen.{CompilationNamespace, CompilationSource, Idents}
import dev.bosatsu.rankn.Type
import org.typelevel.paiges.Doc
import scala.collection.immutable.SortedMap

import Identifier.Bindable
import matchless._

import cats.implicits._

object PythonGen {
  import Code.{ValueLike, Statement, Expression}

  type Module = NonEmptyList[Code.Ident]

  sealed abstract class Env[+A]
  object Env {
    import Code._

    def pure[A](a: A): Env[A] = envMonad.pure(a)

    implicit def envMonad: Monad[Env] =
      new Monad[Env] {
        import Impl._

        type EnvStateS[A] = State[EnvState, A]
        val m = Monad[EnvStateS]
        def pure[A](a: A): Env[A] = EnvImpl(m.pure(a))
        override def map[A, B](ea: Env[A])(fn: A => B): Env[B] =
          EnvImpl(m.map(ea.state)(fn))
        def flatMap[A, B](ea: Env[A])(fn: A => Env[B]): Env[B] =
          EnvImpl(m.flatMap(ea.state)(fn.andThen(_.state)))
        def tailRecM[A, B](a: A)(fn: A => Env[Either[A, B]]): Env[B] =
          EnvImpl(m.tailRecM(a)(fn.andThen(_.state)))
      }

    private object Impl {

      case class BindState(
          binding: Bindable,
          count: Int,
          stack: List[Code.Ident]
      ) {
        def currentOption: Option[Code.Ident] = stack.headOption

        def current: Code.Ident =
          stack match {
            case h :: _ => h
            case Nil    =>
              sys.error(
                s"invariant violation: $binding, count = $count has no bindings."
              )
          }

        def next: (BindState, Code.Ident) = {
          val pname =
            Code.Ident(
              Idents.escape("___b", binding.sourceCodeRepr + count.toString)
            )
          (copy(count = count + 1, stack = pname :: stack), pname)
        }

        def push(ident: Code.Ident): BindState =
          copy(stack = ident :: stack)

        def pop: BindState =
          stack match {
            case _ :: tail => copy(stack = tail)
            case Nil       =>
              sys.error(
                s"invariant violation: $binding, count = $count has no bindings to pop"
              )
          }
      }
      object BindState {
        def empty(b: Bindable): BindState = BindState(b, 0, Nil)
      }

      case class EnvState(
          imports: Map[Module, Code.Ident],
          helpers: Map[String, Code.Ident],
          bindings: Map[Bindable, BindState],
          tops: Set[Bindable],
          nextTmp: Long,
          lifted: Vector[Statement]
      ) {

        def bind(b: Bindable): (EnvState, Code.Ident) = {
          val bs = bindings.getOrElse(b, BindState.empty(b))
          val (bs1, pname) = bs.next

          (
            copy(
              bindings = bindings.updated(b, bs1)
            ),
            pname
          )
        }

        def bindTo(b: Bindable, ident: Code.Ident): EnvState = {
          val bs = bindings.getOrElse(b, BindState.empty(b))
          copy(bindings = bindings.updated(b, bs.push(ident)))
        }

        def deref(b: Bindable): Code.Ident =
          // see if we are shadowing, or top level
          bindings.get(b).flatMap(_.currentOption) match {
            case Some(h)      => h
            case _ if tops(b) => escape(b)
            case other        =>
              // $COVERAGE-OFF$
              throw new IllegalStateException(
                s"unexpected deref: $b with bindings: $other, in $this"
              )
            // $COVERAGE-ON$
          }

        def unbind(b: Bindable): EnvState =
          bindings.get(b) match {
            case Some(bs) =>
              copy(bindings = bindings.updated(b, bs.pop))
            case other =>
              // $COVERAGE-OFF$
              throw new IllegalStateException(
                s"invalid scope: $other for $b with $bindings"
              )
            // $COVERAGE-ON$
          }

        def getNextTmp: (EnvState, Long) =
          (copy(nextTmp = nextTmp + 1L), nextTmp)

        def topLevel(b: Bindable): (EnvState, Code.Ident) =
          (copy(tops = tops + b), escape(b))

        def addImport(mod: Module): (EnvState, Code.Ident) =
          imports.get(mod) match {
            case Some(alias) => (this, alias)
            case None        =>
              val impNumber = imports.size
              val alias = Code.Ident(
                Idents.escape("bsts_i", mod.last.name + impNumber.toString)
              )
              (copy(imports = imports.updated(mod, alias)), alias)
          }

        def helper(key: String): Option[Code.Ident] =
          helpers.get(key)

        def addHelper(
            key: String,
            ident: Code.Ident,
            stmts: List[Statement]
        ): EnvState =
          copy(
            helpers = helpers.updated(key, ident),
            lifted = lifted ++ stmts
          )

        def lift(stmt: Statement): EnvState =
          copy(lifted = lifted :+ stmt)

        def importStatements: List[Code.Import] =
          imports.iterator
            .map { case (path, alias) =>
              val modName = path.map(_.name).toList.mkString(".")
              Code.Import(modName, Some(alias))
            }
            .toList
            .sortBy(_.modname)
      }

      implicit class EnvOps[A](val env: Env[A]) extends AnyVal {
        def state: State[EnvState, A] =
          env.asInstanceOf[EnvImpl[A]].state
      }

      def emptyState: EnvState =
        EnvState(Map.empty, Map.empty, Map.empty, Set.empty, 0L, Vector.empty)

      case class EnvImpl[A](state: State[EnvState, A]) extends Env[A]

      def env[A](fn: EnvState => (EnvState, A)): Env[A] =
        EnvImpl(State(fn))

      def read[A](fn: EnvState => A): Env[A] =
        EnvImpl(State(state => (state, fn(state))))

      def update(fn: EnvState => EnvState): Env[Unit] =
        EnvImpl(State(state => (fn(state), ())))

      def run[A](env: Env[A]): (EnvState, A) =
        env.state.run(emptyState).value
    }

    def render(env: Env[List[Statement]]): Doc = {
      val (state, stmts) = Impl.run(env)

      val imps = state.importStatements
      val lifted = state.lifted.toList
      val pinned = state.tops.iterator.map(escape).toSet
      val allStmts = Code.optimizeStatements(lifted ::: stmts, pinned)

      val impDocs = Doc.intercalate(Doc.hardLine, imps.map(Code.toDoc))
      val twoLines = Doc.hardLine + Doc.hardLine
      Doc.intercalate(twoLines, impDocs :: allStmts.map(Code.toDoc))
    }

    // allocate a unique identifier for b
    def bind(b: Bindable): Env[Code.Ident] =
      Impl.env(_.bind(b))

    def bindTo(b: Bindable, ident: Code.Ident): Env[Unit] =
      Impl.update(_.bindTo(b, ident))

    // get the mapping for a name in scope
    def deref(b: Bindable): Env[Code.Ident] =
      Impl.read(_.deref(b))

    // release the current scope for b
    def unbind(b: Bindable): Env[Unit] =
      Impl.update(_.unbind(b))

    def nameForAnon(long: Long): Env[Code.Ident] =
      Env.pure(Code.Ident(s"___a$long"))

    def newAssignableVar: Env[Code.Ident] =
      Impl
        .env(_.getNextTmp)
        .map { long =>
          Code.Ident(s"___t$long")
        }

    def newHoistedDefName: Env[Code.Ident] =
      Impl
        .env(_.getNextTmp)
        .map { long =>
          Code.Ident(s"___h$long")
        }

    def lift(stmt: Statement): Env[Unit] =
      Impl.update(_.lift(stmt))

    def importPackage(ident: NonEmptyList[String]): Env[Code.Ident] =
      importEscape(ident)

    def importEscape(parts: NonEmptyList[String]): Env[Code.Ident] =
      importLiteral(parts.map(escapeModule))

    def importLiteral(parts: NonEmptyList[Code.Ident]): Env[Code.Ident] =
      Impl.env(_.addImport(parts))

    def ensureHelper(
        key: String
    )(build: Code.Ident => Env[List[Statement]]): Env[Code.Ident] =
      Impl.read(_.helper(key)).flatMap {
        case Some(ident) => Env.pure(ident)
        case None        =>
          for {
            helperName <- newHoistedDefName
            stmts <- build(helperName)
            _ <- Impl.update(_.addHelper(key, helperName, stmts))
          } yield helperName
      }

    // top level names are imported across files so they have
    // to be consistently transformed
    def topLevelName(n: Bindable): Env[Code.Ident] =
      Impl.env(_.topLevel(n))

    def onLastsM(
        cs: List[ValueLike]
    )(fn: List[Expression] => Env[ValueLike]): Env[ValueLike] = {
      def loop(
          cs: List[ValueLike],
          setup: Statement,
          args: List[Expression]
      ): Env[ValueLike] =
        cs match {
          case Nil =>
            val res = fn(args.reverse)
            setup match {
              case Code.Pass => res
              case _         => res.map(setup.withValue(_))
            }
          case (e: Expression) :: t            => loop(t, setup, e :: args)
          case (ifelse @ IfElse(_, _)) :: tail =>
            // we allocate a result and assign
            // the result on each value
            Env.newAssignableVar.flatMap { v =>
              loop(tail, setup :+ (v := ifelse), v :: args)
            }
          case WithValue(decl, v) :: tail =>
            loop(v :: tail, setup :+ decl, args)
        }

      loop(cs, Code.Pass, Nil)
    }

    def onLasts(cs: List[ValueLike])(
        fn: List[Expression] => ValueLike
    ): Env[ValueLike] =
      onLastsM(cs)(fn.andThen(Env.pure(_)))

    def onLastM(
        c: ValueLike
    )(fn: Expression => Env[ValueLike]): Env[ValueLike] =
      onLastsM(c :: Nil) {
        case x :: Nil => fn(x)
        case other    =>
          // $COVERAGE-OFF$
          throw new IllegalStateException(
            s"expected list to have size 1: $other"
          )
        // $COVERAGE-ON$
      }

    def onLast(c: ValueLike)(fn: Expression => ValueLike): Env[ValueLike] =
      onLastM(c)(fn.andThen(Env.pure(_)))

    def onLast2(c1: ValueLike, c2: ValueLike)(
        fn: (Expression, Expression) => ValueLike
    ): Env[ValueLike] =
      onLasts(c1 :: c2 :: Nil) {
        case x1 :: x2 :: Nil => fn(x1, x2)
        case other           =>
          // $COVERAGE-OFF$
          throw new IllegalStateException(
            s"expected list to have size 2: $other"
          )
        // $COVERAGE-ON$
      }

    def ifElse1(
        cond: ValueLike,
        tCase: ValueLike,
        fCase: ValueLike
    ): Env[ValueLike] =

      cond match {
        case cx: Expression =>
          Env.pure(Code.ValueLike.ifThenElse(cx, tCase, fCase))
        case WithValue(cs, cv) =>
          // Nest into the condition
          ifElse1(cv, tCase, fCase).map(cs.withValue(_))
        case ife @ IfElse(ccond, celse) if ife.returnsBool =>
          // this is basically the distributive property over if/else
          // if (if (c) then x else y) then z else w ==
          // if (c) then (if x then z else w) else (if y then z else w)
          (
            ccond.traverse { case (c, ct) =>
              ifElse1(ct, tCase, fCase)
                .map(r => (c, r))
            },
            ifElse1(celse, tCase, fCase)
          )
            .flatMapN { (conds, elseCase) =>
              ifElse(conds, elseCase)
            }
        case _ =>
          for {
            // allocate a new unshadowable var
            cv <- Env.newAssignableVar
            res <- ifElse1(cv, tCase, fCase)
          } yield (cv := cond).withValue(res)
      }

    def ifElse(
        conds: NonEmptyList[(ValueLike, ValueLike)],
        elseV: ValueLike
    ): Env[ValueLike] = {
      // for all the non-expression conditions, we need to defer evaluating them
      // until they are really needed
      val (c, t) = conds.head
      NonEmptyList.fromList(conds.tail) match {
        case Some(rest) =>
          ifElse(rest, elseV).flatMap { fcase =>
            ifElse1(c, t, fcase)
          }
        case None => ifElse1(c, t, elseV)
      }
    }

    def ifElseS(
        cond: ValueLike,
        thenS: Statement,
        elseS: Statement
    ): Env[Statement] =
      cond match {
        case x: Expression       => Env.pure(Code.ifElseS(x, thenS, elseS))
        case WithValue(stmt, vl) =>
          ifElseS(vl, thenS, elseS).map(stmt +: _)
        case ife @ IfElse(ifs, elseCond) if ife.returnsBool =>
          // every branch has a statically known boolean result
          (
            ifs.traverse { case (cond, t) =>
              ifElseS(t, thenS, elseS)
                .map(s => (cond, s))
            },
            ifElseS(elseCond, thenS, elseS)
          )
            .mapN { (ifs, elseCond) =>
              Code.ifStatement(ifs, Some(elseCond))
            }
        case v =>
          // this is a branch, don't multiply code by writing on each
          // branch, that could give an exponential blowup
          Env.newAssignableVar
            .map { tmp =>
              Code.block(
                tmp := v,
                Code.ifElseS(tmp, thenS, elseS)
              )
            }
      }

    def andCode(c1: ValueLike, c2: ValueLike): Env[ValueLike] =
      (c1, c2) match {
        case (e1: Expression, _) =>
          c2 match {
            case e2: Expression => Env.pure(e1.evalAnd(e2))
            case _              =>
              // and(x, y) == if x: y else: False
              Env.pure(Code.ValueLike.ifThenElse(e1, c2, Code.Const.False))
          }
        case (ife @ IfElse(cs, e), x2)
            if ife.returnsBool || x2.isInstanceOf[Expression] =>
          // push down into the lhs since this won't increase the final branch count
          (
            cs.traverse { case (c, t) => andCode(t, x2).map(t => (c, t)) },
            andCode(e, x2)
          ).mapN(IfElse(_, _))
        case (WithValue(s, c1), c2) =>
          andCode(c1, c2).map(s.withValue(_))
        case _ =>
          // we don't nest pairs of IfElse if the tails can't be evaluated now
          // since that could cause an exponential explosion of code size
          Env.onLastM(c1)(andCode(_, c2))
      }

    def makeDef(
        defName: Code.Ident,
        arg: NonEmptyList[Code.Ident],
        v: ValueLike
    ): Code.Def =
      Code.Def(defName, arg.toList, toReturn(v))

  }
  // we escape by prefixing by three underscores, ___ and n (for name)
  // we use other ___x escapes for different name spaces, e.g. tmps, and anons
  // then we escape _ by __ and any character outside the allowed
  // range by _base 62_
  // ___t: tmp
  // ___a anons
  // ___n: name
  // ___m: modules
  // ___i: import alias
  // ___b: shadowable (internal) names
  def escape(n: Bindable): Code.Ident = {
    val str = n.sourceCodeRepr
    if (
      !str.startsWith("___") && Code.python2Name.matcher(str).matches && !Code
        .pyKeywordList(str) && !Code.pyBuiltinNames(str)
    ) Code.Ident(str)
    else {
      // we need to escape
      Code.Ident(Idents.escape("___n", str))
    }
  }

  def escapeModule(str: String): Code.Ident =
    if (
      !str.startsWith("___") && Code.python2Name.matcher(str).matches && !Code
        .pyKeywordList(str)
    ) Code.Ident(str)
    else {
      // we need to escape
      Code.Ident(Idents.escape("___m", str))
    }

  private def stmtOf[K](
      name: Bindable,
      me: Expr[K],
      ops: Impl.Ops[K]
  ): Env[Statement] = {
    // if we have a top level let rec with the same name, handle it more cleanly
    me match {
      // NOTE: FromTypedExpr lifts free variables into Lambda.captures,
      // so top-level bindings that produce functions show up as Lambda (or the
      // let-rec pattern above). We don't expect general Let-chains ending in a
      // Lambda here, so we fall through to ops.loop below.
      case fn: Lambda[K] =>
        for {
          nm <- Env.topLevelName(name)
          res <- ops.topFn(nm, fn, None, None)
        } yield res
      case _ =>
        for {
          // name is not in scope yet
          ve <- ops.loop(me, None, None)
          nm <- Env.topLevelName(name)
        } yield nm := ve
    }
  }

  private def unitTestClass(
      importedName: Code.Ident,
      tmpVar: Code.Ident,
      testValue: Code.Expression
  ): Statement = {
    import Impl._

    val loopName = Code.Ident("test_loop")
    val argName = Code.Ident("value")
    val selfName = Code.Ident("self")

    val isAssertion: Code.Expression =
      argName.get(0) =:= 0

    // Assertion(bool, msg)
    val testAssertion: Code.Statement =
      Code.Call(
        Code.Apply(
          selfName.dot(Code.Ident("assertTrue")),
          argName.get(1) :: argName.get(2) :: Nil
        )
      )

    // TestSuite(suiteName, tests)
    val testSuite: Code.Statement =
      Code.block(
        tmpVar := argName.get(2), // get the test list
        Code.While(
          isNonEmpty(tmpVar),
          Code.block(
            Code.Call(Code.Apply(loopName, headList(tmpVar) :: Nil)),
            tmpVar := tailList(tmpVar)
          )
        )
      )

    val loopBody: Code.Statement =
      Code.IfStatement(
        NonEmptyList.one((isAssertion, testAssertion)),
        Some(testSuite)
      )

    val recTest =
      Code.Def(loopName, argName :: Nil, loopBody)

    val body =
      Code.block(recTest, Code.Call(Code.Apply(loopName, testValue :: Nil)))

    val defBody =
      Code.Def(Code.Ident("test_all"), selfName :: Nil, body)

    Code.ClassDef(
      Code.Ident("BosatsuTests"),
      List(importedName.dot(Code.Ident("TestCase"))),
      defBody
    )
  }

  private def addUnitTest(name: Bindable): Env[Statement] =
    // we could inspect the Expr, but for now, we will just put
    // everything in a single test:
    // class BosatsuTests(unittest.TestCase):
    //   def test_all(self):
    //     # iterate through making assertions
    //
    (
      Env.importLiteral(NonEmptyList.one(Code.Ident("unittest"))),
      Env.newAssignableVar,
      Env.topLevelName(name)
    )
      .mapN(unitTestClass(_, _, _))

  private def addProgUnitTest(name: Bindable): Env[Statement] =
    (
      Env.importLiteral(NonEmptyList.one(Code.Ident("unittest"))),
      Env.importLiteral(NonEmptyList.one(Code.Ident("ProgExt"))),
      Env.newAssignableVar,
      Env.topLevelName(name)
    )
      .mapN { (unittestName, progExtName, tmpVar, testName) =>
        val testValue =
          Code.Apply(progExtName.dot(Code.Ident("run_test")), testName :: Nil)
        unitTestClass(unittestName, tmpVar, testValue)
      }

  private def addMainEval(
      name: Bindable,
      mod: Module,
      ci: Code.Ident
  ): Env[Statement] =
    /*
     * this does:
     * if __name__ == "__main__":
     *   from Module import ci
     *   ci(name)
     */
    (Env.importLiteral(mod), Env.topLevelName(name))
      .mapN { (importedName, argName) =>
        Code.mainStatement(
          Code.Call(importedName.dot(ci)(argName))
        )
      }

  private val modParser: P[(Module, Code.Ident)] = {
    val identParser: P[Code.Ident] = Parser.py2Ident.map(Code.Ident(_))
    P.repSep(identParser, min = 2, sep = P.char('.'))
      .map { items =>
        // min = 2 ensures this is safe
        (NonEmptyList.fromListUnsafe(items.init.toList), items.last)
      }
  }

  // parses a nested map with
  //
  // { packageName: { bind: foo.bar.baz } }
  //
  val externalParser: P[List[(PackageName, Bindable, Module, Code.Ident)]] = {

    val inner: P[List[(Bindable, (Module, Code.Ident))]] =
      Parser.dictLikeParser(Identifier.bindableParser, modParser)

    val outer: P[List[(PackageName, List[(Bindable, (Module, Code.Ident))])]] =
      Parser.maybeSpacesAndLines.with1 *> Parser.dictLikeParser(
        PackageName.parser,
        inner
      ) <* Parser.maybeSpacesAndLines

    outer.map { items =>
      items.flatMap { case (p, bs) =>
        bs.map { case (b, (m, i)) => (p, b, m, i) }
      }
    }
  }

  // parses a map of of evaluators
  // { fullyqualifiedType: foo.bar.baz, }
  val evaluatorParser: P[List[(Type, (Module, Code.Ident))]] =
    Parser.maybeSpacesAndLines.with1 *> Parser.dictLikeParser(
      Type.fullyResolvedParser,
      modParser
    ) <* Parser.maybeSpacesAndLines

  def renderSource[S](
      src: S,
      externals: Map[(PackageName, Bindable), (Module, Code.Ident)],
      evaluators: Map[PackageName, (Bindable, Module, Code.Ident)]
  )(implicit
      CS: CompilationSource[S],
      ec: Par.EC
  ): SortedMap[CS.ScopeKey, Map[PackageName, (Module, Doc)]] = {
    val ns = CS.namespace(src)
    renderAll(ns, externals, evaluators)
  }

  // compile a set of packages given a set of external remappings
  def renderAll[K](
      ns: CompilationNamespace[K],
      externals: Map[(PackageName, Bindable), (Module, Code.Ident)],
      evaluators: Map[PackageName, (Bindable, Module, Code.Ident)]
  )(implicit ec: Par.EC): SortedMap[K, Map[PackageName, (Module, Doc)]] = {

    val pm = ns.compiled
    val externalRemap: (PackageName, Bindable) => Env[Option[ValueLike]] = {
      (p, b) =>
        externals.get((p, b)) match {
          case None         => Env.pure(None)
          case Some((m, i)) =>
            Env
              .importLiteral(m)
              .map(alias => Some(Code.DotSelect(alias, i)))
        }
    }

    // Use one function object across packages when Predef is part of the
    // output. Standalone packages must also work without a Predef module.
    val predef = pm.iterator.collectFirst {
      case (key, packs) if packs.contains(PackageName.PredefName) =>
        ns.identOf(key, PackageName.PredefName)
    }
    val identityName = Code.Ident("___identity")
    def identityDef(name: Code.Ident): Statement = {
      val arg = Code.Ident("x")
      Env.makeDef(name, NonEmptyList.one(arg), arg)
    }

    val all = pm
      .transform { (k, pm) =>
        val testsK =
          if (ns.isRoot(k)) ns.testEntries
          else Map.empty[PackageName, Either[Package.TestDiscoveryError, Package.TestEntry[Any]]]
        val evaluatorsK =
          if (ns.isRoot(k)) evaluators else Map.empty[PackageName, Nothing]

        pm.toList
          .traverse { case (p, lets) =>
            Par.start {
              val module = ns.identOf(k, p)
              val identityFn: Env[Expression] = predef match {
                case Some(owner) if module === owner => Env.pure(identityName)
                case Some(owner) =>
                  Env.importPackage(owner).map(_.dot(identityName))
                case None =>
                  Env.ensureHelper("identity")(name => Env.pure(identityDef(name) :: Nil))
              }
              val ops = new Impl.Ops(p, externalRemap, ns, identityFn)
              val stmts0 =
                (if (predef.exists(_ === module)) Env.lift(identityDef(identityName))
                 else Monad[Env].unit) *>
                  lets.traverse { case (b, x) => stmtOf(b, x, ops) }

              val evalStmt: Env[Option[Statement]] =
                evaluatorsK.get(p).traverse { case (b, m, c) =>
                  addMainEval(b, m, c)
                }

              val testStmt: Env[Option[Statement]] =
                testsK.get(p) match {
                  case Some(Right(Package.TestEntry.PlainTest(bindable, _, _))) =>
                    addUnitTest(bindable).map(Some(_))
                  case Some(Right(Package.TestEntry.ProgTest(bindable, _, _)))  =>
                    addProgUnitTest(bindable).map(Some(_))
                  case _ =>
                    Env.pure(None)
                }

              val stmts = (stmts0, testStmt, evalStmt)
                .mapN { (s, optT, optM) =>
                  s :++ optT.toList :++ optM.toList
                }

              def modName(p: NonEmptyList[String]): Module =
                p.map(escapeModule) :+ Code.Ident("__init__.py")

              (p, (modName(module), Env.render(stmts)))
            }
          }
      }
      .sequence[Par.F, List[(PackageName, (Module, Doc))]]

    Par
      .await(all)
      .transform((_, vs) => vs.toMap)
  }

  // These are values replaced with python operations
  def intrinsicValues: Map[PackageName, Set[Bindable]] =
    Impl.PredefExternal.resultsByPackage.view.mapValues(_.keySet).toMap

  private object Impl {

    val emptyList: Expression =
      Code.MakeTuple(Code.fromInt(0) :: Nil)

    def consList(head: Expression, tail: Expression): Expression =
      Code.MakeTuple(List(Code.fromInt(1), head, tail))

    def isNonEmpty(expr: Expression): Expression =
      Code.Op(expr.get(0), Code.Const.Neq, Code.fromInt(0)).simplify

    def headList(lst: Expression): Expression =
      lst.get(1).simplify

    def tailList(lst: Expression): Expression =
      lst.get(2).simplify

    object PredefExternal {
      private val predefPackage: PackageName = PackageName.PredefName
      private val arrayPackage: PackageName = ReservedPackage.Array.name
      private val float64Package: PackageName = ReservedPackage.Float64.name
      private val pyStringCmpHelperKey = "py_string_cmp_helper"

      private def cmpExpr(
          arg0: Code.Expression,
          arg1: Code.Expression
      ): Code.Expression =
        Code
          .Ternary(
            0,
            arg0 :< arg1,
            Code.Ternary(1, arg0 =:= arg1, 2)
          )
          .simplify

      private val cmpFn: List[ValueLike] => Env[ValueLike] = { input =>
        Env.onLast2(input.head, input.tail.head) { (arg0, arg1) =>
          cmpExpr(arg0, arg1)
        }
      }

      private def utf8Bytes(expr: Code.Expression): Code.Expression =
        expr.dot(Code.Ident("encode"))(Code.PyString("utf-8"))

      private def utf32Bytes(expr: Code.Expression): Code.Expression =
        expr.dot(Code.Ident("encode"))(Code.PyString("utf-32-be"))

      private def cmpEncodedFn(
          encode: Code.Expression => Code.Expression
      ): List[ValueLike] => Env[ValueLike] = { input =>
        (Env.newAssignableVar, Env.newAssignableVar).mapN { (enc0, enc1) =>
          Env.onLast2(input.head, input.tail.head) { (arg0, arg1) =>
            Code
              .block(
                enc0 := encode(arg0),
                enc1 := encode(arg1)
              )
              .withValue(cmpExpr(enc0, enc1))
          }
        }.flatten
      }

      private val cmpUtf32Fn: List[ValueLike] => Env[ValueLike] =
        cmpEncodedFn(utf32Bytes)

      private def buildPyStringCmpHelper(
          helperName: Code.Ident
      ): Env[List[Statement]] = {
        val probeLeft = Code.PyString("\uE000")
        val probeRight = Code.PyString(new String(Character.toChars(0x10000)))
        val probe = probeLeft :< probeRight

        for {
          nativeName <- Env.newHoistedDefName
          utf8Name <- Env.newHoistedDefName
          arg0 <- Env.newAssignableVar
          arg1 <- Env.newAssignableVar
          utf8Arg0 <- Env.newAssignableVar
          utf8Arg1 <- Env.newAssignableVar
        } yield {
          val args = NonEmptyList.of(arg0, arg1)
          val nativeDef = Env.makeDef(nativeName, args, cmpExpr(arg0, arg1))
          val utf8Def = Env.makeDef(
            utf8Name,
            args,
            Code
              .block(
                utf8Arg0 := utf8Bytes(arg0),
                utf8Arg1 := utf8Bytes(arg1)
              )
              .withValue(cmpExpr(utf8Arg0, utf8Arg1))
          )
          val helperAssign =
            helperName := Code.Ternary(nativeName, probe, utf8Name).simplify

          nativeDef :: utf8Def :: helperAssign :: Nil
        }
      }

      private[Impl] val cmpStringFn: List[ValueLike] => Env[ValueLike] = { input =>
        Env.ensureHelper(pyStringCmpHelperKey)(buildPyStringCmpHelper)
          .flatMap { helperName =>
            Env.onLast2(input.head, input.tail.head) { (arg0, arg1) =>
              Code.Apply(helperName, arg0 :: arg1 :: Nil)
            }
          }
      }

      private def mathModule: Env[Code.Ident] =
        Env.importLiteral(NonEmptyList.one(Code.Ident("math")))

      private def structModule: Env[Code.Ident] =
        Env.importLiteral(NonEmptyList.one(Code.Ident("struct")))

      // Array intrinsics need concrete Int64 runtime helpers even when the
      // surrounding package never mentions those globals in Bosatsu source.
      private def progExtModule: Env[Code.Ident] =
        Env.importLiteral(NonEmptyList.one(Code.Ident("ProgExt")))

      private def boxInt64(expr: Code.Expression): Env[Code.Expression] =
        progExtModule.map(_.dot(Code.Ident("int_low_bits_to_Int64"))(expr))

      private def unboxInt64(expr: Code.Expression): Env[Code.Expression] =
        progExtModule.map(_.dot(Code.Ident("int64_to_Int"))(expr))

      private def unaryMath(name: String): List[ValueLike] => Env[ValueLike] = {
        input =>
          mathModule.flatMap { math =>
            Env.onLast(input.head) { arg =>
              math.dot(Code.Ident(name))(arg)
            }
          }
      }

      private def binaryMath(
          name: String
      ): List[ValueLike] => Env[ValueLike] = { input =>
        mathModule.flatMap { math =>
          Env.onLast2(input.head, input.tail.head) { (left, right) =>
            math.dot(Code.Ident(name))(left, right)
          }
        }
      }

      // an intrinsic takes its lowered arguments and returns the result
      private type Intrinsic = List[ValueLike] => Env[ValueLike]

      private val posInfExpr: Code.Expression =
        Code.PyFloat(Double.PositiveInfinity)
      private val negInfExpr: Code.Expression =
        Code.PyFloat(Double.NegativeInfinity)
      private val nanExpr: Code.Expression = Code.PyFloat(Double.NaN)
      private val zeroFloatExpr: Code.Expression = Code.PyFloat(0.0)

      // Python's math functions raise ValueError or OverflowError where
      // java.lang.Math (the evaluator) and C return NaN or an infinity, and
      // math.floor/ceil return ints. Each guarded function becomes a module
      // helper that returns the IEEE 754 result instead, evaluating its
      // argument once.
      private def guardedUnaryMath(name: String)(
          body: (Code.Ident, Code.Ident) => Code.Expression
      ): Intrinsic = { input =>
        mathModule.flatMap { math =>
          Env
            .ensureHelper(s"float64_${name}_helper") { helperName =>
              Env.newAssignableVar.map { x =>
                Env.makeDef(
                  helperName,
                  NonEmptyList.one(x),
                  body(math, x).simplify
                ) :: Nil
              }
            }
            .flatMap { helper =>
              Env.onLast(input.head)(arg => helper(arg))
            }
        }
      }

      private def mathCall(
          math: Code.Ident,
          name: String,
          args: Code.Expression*
      ): Code.Expression =
        math.dot(Code.Ident(name))(args*)

      // NaN outside the domain, like java.lang.Math.
      private def nanWhen(
          name: String
      )(cond: (Code.Ident, Code.Ident) => Code.Expression): Intrinsic =
        guardedUnaryMath(name) { (math, x) =>
          Code.Ternary(nanExpr, cond(math, x), mathCall(math, name, x))
        }

      // log(x) for x <= 0: -inf at zero (either sign), NaN below.
      private def logGuarded(name: String): Intrinsic =
        guardedUnaryMath(name) { (math, x) =>
          Code.Ternary(
            mathCall(math, name, x),
            x :> zeroFloatExpr,
            Code.Ternary(negInfExpr, x =:= zeroFloatExpr, nanExpr)
          )
        }

      // The largest doubles whose exp and sinh/cosh are finite. Above them
      // the result overflows, which Python reports with OverflowError.
      private val expFiniteMax = Code.PyFloat(709.782712893384)
      private val sinhFiniteMax = Code.PyFloat(710.4758600739439)

      private def floorCeil(name: String): Intrinsic =
        guardedUnaryMath(name) { (math, x) =>
          // math.floor/ceil raise on NaN and infinities and return an int;
          // copysign restores -0.0, as in floor(-0.0) and ceil(-0.5).
          val nonFinite =
            Code.Op(
              mathCall(math, "isinf", x),
              Code.Const.Or,
              mathCall(math, "isnan", x)
            )
          Code.Ternary(
            x,
            nonFinite,
            mathCall(
              math,
              "copysign",
              Code.Ident("float")(mathCall(math, name, x)),
              x
            )
          )
        }

      private def isInf(math: Code.Ident, x: Code.Ident): Code.Expression =
        mathCall(math, "isinf", x)

      private def outsideUnit(math: Code.Ident, x: Code.Ident): Code.Expression =
        mathCall(math, "fabs", x) :> Code.PyFloat(1.0)

      private val sqrtFn: Intrinsic = nanWhen("sqrt")((_, x) => x :< zeroFloatExpr)
      private val logFn: Intrinsic = logGuarded("log")
      private val log10Fn: Intrinsic = logGuarded("log10")
      private val sinFn: Intrinsic = nanWhen("sin")(isInf)
      private val cosFn: Intrinsic = nanWhen("cos")(isInf)
      private val tanFn: Intrinsic = nanWhen("tan")(isInf)
      private val acosFn: Intrinsic = nanWhen("acos")(outsideUnit)
      private val asinFn: Intrinsic = nanWhen("asin")(outsideUnit)
      private val floorFn: Intrinsic = floorCeil("floor")
      private val ceilFn: Intrinsic = floorCeil("ceil")

      private val expFn: Intrinsic =
        guardedUnaryMath("exp") { (math, x) =>
          Code.Ternary(posInfExpr, x :> expFiniteMax, mathCall(math, "exp", x))
        }

      private val sinhFn: Intrinsic =
        guardedUnaryMath("sinh") { (math, x) =>
          Code.Ternary(
            mathCall(math, "copysign", posInfExpr, x),
            mathCall(math, "fabs", x) :> sinhFiniteMax,
            mathCall(math, "sinh", x)
          )
        }

      private val coshFn: Intrinsic =
        guardedUnaryMath("cosh") { (math, x) =>
          Code.Ternary(
            posInfExpr,
            mathCall(math, "fabs", x) :> sinhFiniteMax,
            mathCall(math, "cosh", x)
          )
        }

      // math.pow raises ValueError for zero to a negative power (a pole) and
      // for a negative number to a non-integer power, and OverflowError when
      // the result is too large. Overflow can't be told apart from a
      // finite result without computing it, so this helper catches both
      // and returns what C99 pow (and PredefImpl.powFloat64) gives.
      private val powFn: List[ValueLike] => Env[ValueLike] = { input =>
        mathModule.flatMap { math =>
          Env
            .ensureHelper("float64_pow_helper") { helperName =>
              (Env.newAssignableVar, Env.newAssignableVar).mapN { (x, y) =>
                val oddInteger =
                  Code.Op(y, Code.Const.Mod, Code.PyFloat(2.0)) =:=
                    Code.PyFloat(1.0)
                val negative = x :< zeroFloatExpr
                val onError = Code
                  .Ternary(
                    Code.Ternary(
                      mathCall(math, "copysign", posInfExpr, x),
                      oddInteger,
                      posInfExpr
                    ),
                    x =:= zeroFloatExpr,
                    Code.Ternary(
                      nanExpr,
                      negative.evalAnd(mathCall(math, "floor", y) =!= y),
                      Code.Ternary(
                        negInfExpr,
                        negative.evalAnd(oddInteger),
                        posInfExpr
                      )
                    )
                  )
                  .simplify
                Code.Def(
                  helperName,
                  x :: y :: Nil,
                  Code.TryExcept(
                    Code.Return(mathCall(math, "pow", x, y)),
                    NonEmptyList.of(
                      Code.Ident("ValueError"),
                      Code.Ident("OverflowError")
                    ),
                    Code.Return(onError)
                  )
                ) :: Nil
              }
            }
            .flatMap { helper =>
              Env.onLast2(input.head, input.tail.head)((a, b) => helper(a, b))
            }
        }
      }

      // Python raises on a negative shift count, but a negative left shift
      // is a right shift by the magnitude, and the reverse. A literal count
      // picks the direction here; otherwise a helper picks it at runtime.
      private def shiftFn(left: Boolean): List[ValueLike] => Env[ValueLike] = {
        val (forward, backward) =
          if (left) (Code.Const.BitwiseShiftLeft, Code.Const.BitwiseShiftRight)
          else (Code.Const.BitwiseShiftRight, Code.Const.BitwiseShiftLeft)
        val key = if (left) "int_shift_left_helper" else "int_shift_right_helper"

        { input =>
          Env.onLastsM(input) {
            case a :: (b @ Code.PyInt(k)) :: Nil =>
              Env.pure(
                if (k.signum >= 0) a.eval(forward, b)
                else a.eval(backward, Code.PyInt(k.negate))
              )
            case a :: b :: Nil =>
              Env
                .ensureHelper(key) { helperName =>
                  (Env.newAssignableVar, Env.newAssignableVar).mapN { (x, n) =>
                    Env.makeDef(
                      helperName,
                      NonEmptyList.of(x, n),
                      Code.Ternary(
                        Code.Op(x, forward, n),
                        !(n :< Code.Const.Zero),
                        Code.Op(x, backward, Code.Const.Zero.evalMinus(n))
                      )
                    ) :: Nil
                  }
                }
                .map(helper => helper(a, b))
            case other =>
              // $COVERAGE-OFF$
              throw new IllegalStateException(
                s"expected arity 2 got: $other"
              )
            // $COVERAGE-ON$
          }
        }
      }

      // Python 3.11+ refuses int <-> decimal string conversions over 4300
      // digits (sys.set_int_max_str_digits). Below about 3900 digits
      // (13000 bits) these helpers use str/int directly; above, they split
      // the number in half by decimal digits and recurse.
      private val intStrDirectBits = Code.fromInt(13000)
      private val intStrDirectDigits = Code.fromInt(4000)

      private def intToStringHelper: Env[Code.Ident] =
        Env.ensureHelper("int_to_string_helper") { helperName =>
          (Env.newAssignableVar, Env.newAssignableVar, Env.newAssignableVar)
            .mapN { (n, k, qr) =>
              val bits = n.dot(Code.Ident("bit_length"))()
              val big =
                Code
                  .block(
                    // about half the digits: bits * log10(2) / 2
                    k := Code.Op(
                      Code.Op(bits, Code.Const.Times, Code.fromInt(3)),
                      Code.Const.Div,
                      Code.fromInt(20)
                    ),
                    qr := Code.Ident("divmod")(
                      n,
                      Code.Ident("pow")(Code.fromInt(10), k)
                    )
                  )
                  .withValue(
                    Code.Op(
                      helperName(qr.get(0)),
                      Code.Const.Plus,
                      helperName(qr.get(1))
                        .dot(Code.Ident("rjust"))(k, Code.PyString("0"))
                    )
                  )
              Env.makeDef(
                helperName,
                NonEmptyList.one(n),
                Code.IfElse(
                  NonEmptyList.of(
                    (
                      bits :< intStrDirectBits,
                      n.dot(Code.Ident("__str__"))()
                    ),
                    (
                      n :< Code.Const.Zero,
                      Code.Op(
                        Code.PyString("-"),
                        Code.Const.Plus,
                        helperName(Code.Const.Zero.evalMinus(n))
                      )
                    )
                  ),
                  big
                )
              ) :: Nil
            }
        }

      // Bosatsu accepts an optional "-" and ASCII digits only. str.isdigit
      // also accepts superscripts, which int() then rejects.
      private def stringToIntHelper: Env[Code.Ident] =
        Env.ensureHelper("string_to_int_helper") { helperName =>
          for {
            parseName <- Env.newHoistedDefName
            ds <- Env.newAssignableVar
            k <- Env.newAssignableVar
            s <- Env.newAssignableVar
            digits <- Env.newAssignableVar
            v <- Env.newAssignableVar
          } yield {
            val len = ds.len()
            val minusK = Code.Const.Zero.evalMinus(k)
            // int(high) * 10**k + int(low), with low the last k digits
            val split = Code.Op(
              Code.Op(
                parseName(Code.SelectRange(ds, None, Some(minusK))),
                Code.Const.Times,
                Code.Ident("pow")(Code.fromInt(10), k)
              ),
              Code.Const.Plus,
              parseName(Code.SelectRange(ds, Some(minusK), None))
            )
            val parseDef = Env.makeDef(
              parseName,
              NonEmptyList.one(ds),
              (k := Code.Op(len, Code.Const.Div, Code.fromInt(2)))
                .withValue(
                  Code.Ternary(
                    Code.Ident("int")(ds),
                    !(intStrDirectDigits :< len),
                    split
                  )
                )
            )
            val negative =
              s.dot(Code.Ident("startswith"))(Code.PyString("-"))
            val helperDef = Env.makeDef(
              helperName,
              NonEmptyList.one(s),
              Code
                .block(
                  digits := Code.Ternary(
                    Code.SelectRange(s, Some(Code.Const.One), None),
                    negative,
                    s
                  )
                )
                .withValue(
                  Code.IfElse(
                    NonEmptyList.one(
                      (
                        Code.Op(
                          digits =:= Code.PyString(""),
                          Code.Const.Or,
                          digits.dot(Code.Ident("strip"))(
                            Code.PyString("0123456789")
                          ) =!= Code.PyString("")
                        ),
                        Code.MakeTuple(Code.Const.Zero :: Nil)
                      )
                    ),
                    Code
                      .block(v := parseName(digits))
                      .withValue(
                        Code.MakeTuple(
                          Code.Const.One :: Code.Ternary(
                            Code.Const.Zero.evalMinus(v),
                            negative,
                            v
                          ) :: Nil
                        )
                      )
                  )
                )
            )
            parseDef :: helperDef :: Nil
          }
        }

      private val unsigned64TopBitExpr = Code.PyInt(
        java.math.BigInteger.ONE.shiftLeft(63)
      )
      private val unsigned32ModExpr =
        Code.PyInt(java.math.BigInteger.ONE.shiftLeft(32))
      private val unsigned64ModExpr =
        Code.PyInt(java.math.BigInteger.ONE.shiftLeft(64))
      private val maxFiniteFloatIntExpr = Code.PyInt(
        new java.math.BigInteger(
          "179769313486231570814527423731704356798070567525844996598917476803157260780028538760589558632766878171540458953514382464234321326889464182768467546703537516986049910576551282076245490090389328944075868508455133942304583236903222948165808559332123348274797826204144723168738177180919299881250404026184124858368"
        )
      )

      private def signedToUnsignedBits64(
          bits: Code.Expression
      ): Code.Expression =
        Code
          .Ternary(
            bits.evalPlus(unsigned64ModExpr),
            bits :< Code.Const.Zero,
            bits
          )
          .simplify

      private def floatToUnsignedBits64(
          struct: Code.Expression,
          arg: Code.Expression
      ): Code.Expression = {
        val signedBits = struct
          .dot(Code.Ident("unpack"))(
            Code.PyString(">q"),
            struct.dot(Code.Ident("pack"))(Code.PyString(">d"), arg)
          )
          .get(0)
        signedToUnsignedBits64(
          signedBits
        )
      }

      private def unsignedToSignedBits64(
          bits: Code.Expression
      ): Code.Expression = {
        val bits1 = bits.eval(Code.Const.Mod, unsigned64ModExpr)
        Code
          .Ternary(
            bits1.evalMinus(unsigned64ModExpr),
            !(bits1 :< unsigned64TopBitExpr),
            bits1
          )
          .simplify
      }

      private def unsignedBits64ToFloat(
          struct: Code.Expression,
          bits: Code.Expression
      ): Code.Expression = {
        val signedBits = unsignedToSignedBits64(bits)
        struct
          .dot(Code.Ident("unpack"))(
            Code.PyString(">d"),
            struct
              .dot(Code.Ident("pack"))(
                Code.PyString(">q"),
                signedBits
              )
          )
          .get(0)
      }

      private val cmpFloatFn: List[ValueLike] => Env[ValueLike] = { input =>
        mathModule.flatMap { math =>
          Env.onLast2(input.head, input.tail.head) { (arg0, arg1) =>
            val aNaN = math.dot(Code.Ident("isnan"))(arg0)
            val bNaN = math.dot(Code.Ident("isnan"))(arg1)
            val neitherNaN = Code
              .Ternary(
                0,
                arg0 :< arg1,
                Code.Ternary(1, arg0 =:= arg1, 2)
              )
              .simplify
            Code
              .Ternary(
                Code.Ternary(1, bNaN, 0),
                aNaN,
                Code.Ternary(2, bNaN, neitherNaN)
              )
              .simplify
          }
        }
      }

      private val eqFloatFn: List[ValueLike] => Env[ValueLike] = { input =>
        mathModule.flatMap { math =>
          Env.onLast2(input.head, input.tail.head) { (arg0, arg1) =>
            val bothNaN =
              math.dot(Code.Ident("isnan"))(arg0).evalAnd(
                math.dot(Code.Ident("isnan"))(arg1)
              )
            Code.Ternary(Code.Const.True, arg0 =:= arg1, bothNaN).simplify
          }
        }
      }

      private val divFloatFn: List[ValueLike] => Env[ValueLike] = { input =>
        mathModule.flatMap { math =>
          Env.onLast2(input.head, input.tail.head) { (arg0, arg1) =>
            val arg1Zero = arg1 =:= Code.PyFloat(0.0)
            val arg0Zero = arg0 =:= Code.PyFloat(0.0)
            val arg0NaN = math.dot(Code.Ident("isnan"))(arg0)
            val nanVal = Code.Ident("float")(Code.PyString("nan"))
            val infBySign = {
              val signMul = Code.Op(
                math.dot(Code.Ident("copysign"))(Code.PyFloat(1.0), arg0),
                Code.Const.Times,
                math.dot(Code.Ident("copysign"))(Code.PyFloat(1.0), arg1)
              )
              Code
                .Ternary(
                  Code.Ident("float")(Code.PyString("-inf")),
                  signMul :< Code.PyFloat(0.0),
                  Code.Ident("float")(Code.PyString("inf"))
                )
                .simplify
            }

            Code
              .Ternary(
                Code.Ternary(
                  nanVal,
                  Code.Op(arg0NaN, Code.Const.Or, arg0Zero),
                  infBySign
                ),
                arg1Zero,
                Code.Op(arg0, Code.Const.FloatDiv, arg1)
              )
              .simplify
          }
        }
      }

      private val floatToStringFn: List[ValueLike] => Env[ValueLike] = {
        input =>
          structModule.flatMap { struct =>
            mathModule.flatMap { math =>
              Env.onLast(input.head) { arg =>
                val posInf = Code.PyString("\u221E")
                val negInf = Code.PyString("-\u221E")
                val isInf = math.dot(Code.Ident("isinf"))(arg)
                val isNaN = math.dot(Code.Ident("isnan"))(arg)
                val sign =
                  math.dot(Code.Ident("copysign"))(Code.PyFloat(1.0), arg)
                val infString =
                  Code.Ternary(negInf, sign :< Code.PyFloat(0.0), posInf)
                val bits = floatToUnsignedBits64(struct, arg)
                val nanString =
                  Code.Op(Code.PyString("NaN:0x%016x"), Code.Const.Mod, bits)
                Code
                  .Ternary(
                    infString,
                    isInf,
                    Code.Ternary(nanString, isNaN, Code.Ident("repr")(arg))
                  )
                  .simplify
              }
            }
          }
      }

      private val floatBitsToIntFn: List[ValueLike] => Env[ValueLike] = {
        input =>
          structModule.flatMap { struct =>
            Env.onLast(input.head)(arg => floatToUnsignedBits64(struct, arg))
          }
      }

      private val intBitsToFloatFn: List[ValueLike] => Env[ValueLike] = {
        input =>
          structModule.flatMap { struct =>
            Env.onLast(input.head) { arg =>
              unsignedBits64ToFloat(struct, arg)
            }
          }
      }

      private val intBits32ToFloatFn: List[ValueLike] => Env[ValueLike] = {
        input =>
          structModule.flatMap { struct =>
            Env.onLast(input.head) { arg =>
              struct
                .dot(Code.Ident("unpack"))(
                  Code.PyString(">f"),
                  struct
                    .dot(Code.Ident("pack"))(
                      Code.PyString(">I"),
                      arg.eval(Code.Const.Mod, unsigned32ModExpr)
                    )
                )
                .get(0)
            }
          }
      }

      // Rounding to binary32 overflows from 2^128 - 2^103 (halfway between
      // the largest float and 2^128) up. Java's (float) cast gives an
      // infinity there, but struct.pack raises OverflowError, so the helper
      // passes an infinity of the same sign instead.
      private val float32OverflowBelow =
        Code.PyFloat(java.lang.Math.nextDown(3.4028235677973366e38))

      private val floatToBits32Fn: List[ValueLike] => Env[ValueLike] = {
        input =>
          structModule.flatMap { struct =>
            mathModule.flatMap { math =>
              Env
                .ensureHelper("float64_to_float32_bits_helper") { helperName =>
                  Env.newAssignableVar.map { x =>
                    val rounded = Code.Ternary(
                      mathCall(math, "copysign", posInfExpr, x),
                      mathCall(math, "fabs", x) :> float32OverflowBelow,
                      x
                    )
                    Env.makeDef(
                      helperName,
                      NonEmptyList.one(x),
                      struct
                        .dot(Code.Ident("unpack"))(
                          Code.PyString(">I"),
                          struct.dot(Code.Ident("pack"))(
                            Code.PyString(">f"),
                            rounded
                          )
                        )
                        .get(0)
                    ) :: Nil
                  }
                }
                .flatMap(helper => Env.onLast(input.head)(helper(_)))
            }
          }
      }

      private val floatToIntFn: List[ValueLike] => Env[ValueLike] = { input =>
        mathModule.flatMap { math =>
          Env.onLast(input.head) { arg =>
            val noneValue = Code.MakeTuple(Code.Const.Zero :: Nil)
            def someValue(v: Code.Expression): Code.Expression =
              Code.MakeTuple(Code.Const.One :: v :: Nil)
            val nonFinite = Code
              .Op(
                math.dot(Code.Ident("isinf"))(arg),
                Code.Const.Or,
                math.dot(Code.Ident("isnan"))(arg)
              )
              .simplify
            val floorV = math.dot(Code.Ident("floor"))(arg)
            val frac = Code.Op(arg, Code.Const.Minus, floorV).simplify
            val floorInt = Code.Ident("int")(floorV)
            val floorPlusOne =
              Code.Op(floorInt, Code.Const.Plus, Code.Const.One).simplify
            val floorIsEven = Code
              .Op(
                Code.Op(floorInt, Code.Const.Mod, Code.fromInt(2)).simplify,
                Code.Const.Eq,
                Code.Const.Zero
              )
              .simplify
            val tieRounded =
              Code.Ternary(floorInt, floorIsEven, floorPlusOne).simplify
            val roundedInt = Code
              .Ternary(
                floorInt,
                frac :< Code.PyFloat(0.5),
                Code
                  .Ternary(
                    floorPlusOne,
                    frac :> Code.PyFloat(0.5),
                    tieRounded
                  )
                  .simplify
              )
              .simplify
            Code.Ternary(noneValue, nonFinite, someValue(roundedInt)).simplify
          }
        }
      }

      private val intToFloatFn: List[ValueLike] => Env[ValueLike] = { input =>
        Env.onLast(input.head) { arg =>
          val absArg = Code.Ident("abs")(arg)
          val overflow = absArg :> maxFiniteFloatIntExpr
          val infBySign = Code
            .Ternary(
              Code.Ident("float")(Code.PyString("-inf")),
              arg :< Code.Const.Zero,
              Code.Ident("float")(Code.PyString("inf"))
            )
            .simplify
          Code.Ternary(infBySign, overflow, Code.Ident("float")(arg)).simplify
        }
      }

      private val stringToFloatFn: List[ValueLike] => Env[ValueLike] = {
        input =>
          structModule.flatMap { struct =>
            Env.importLiteral(NonEmptyList.one(Code.Ident("re"))).flatMap { re =>
              (Env.newAssignableVar, Env.newAssignableVar).tupled.flatMap {
                case (cleanedVar, cleanedLowerVar) =>
                  Env.onLast(input.head) { s =>
                    val noneValue = Code.MakeTuple(Code.Const.Zero :: Nil)
                    def someValue(v: Code.Expression): Code.Expression =
                      Code.MakeTuple(Code.Const.One :: v :: Nil)
                    val cleaned: Code.Expression = cleanedVar
                    val cleanedLower: Code.Expression = cleanedLowerVar

                    val posInf = Code.Op(
                      cleanedLower,
                      Code.Const.In,
                      Code.MakeTuple(
                        Code.PyString("\u221E") ::
                          Code.PyString("+\u221E") ::
                          Code.PyString("infinity") ::
                          Code.PyString("+infinity") ::
                          Code.PyString("inf") ::
                          Code.PyString("+inf") :: Nil
                      )
                    )
                    val negInf = Code.Op(
                      cleanedLower,
                      Code.Const.In,
                      Code.MakeTuple(
                        Code.PyString("-\u221E") ::
                          Code.PyString("-infinity") ::
                          Code.PyString("-inf") :: Nil
                      )
                    )
                    val isNaN = Code.Op(
                      cleanedLower,
                      Code.Const.In,
                      Code.MakeTuple(
                        Code.PyString(".nan") :: Code.PyString("nan") :: Nil
                      )
                    )
                    val hasNanPrefix =
                      cleanedLower.dot(Code.Ident("startswith"))(
                        Code.PyString("nan:0x")
                      )
                    val hexPart =
                      Code.SelectRange(cleaned, Some(Code.fromInt(6)), None)
                    val fullHex = re
                      .dot(Code.Ident("match"))(
                        Code.PyString("^[0-9a-fA-F]{16}$"),
                        hexPart
                      )
                      =!= Code.Ident("None")
                    val nanByBits = hasNanPrefix.evalAnd(fullHex)
                    val nanBits = Code.Ident("int")(hexPart, Code.fromInt(16))
                    val nanByBitsValue = unsignedBits64ToFloat(struct, nanBits)
                    val isNumeric = re
                      .dot(Code.Ident("match"))(
                        Code.PyString(
                          "^[+-]?(?:\\d+(?:\\.\\d*)?|\\.\\d+)(?:[eE][+-]?\\d+)?$"
                        ),
                        cleaned
                      )
                      =!= Code.Ident("None")
                    val parsedNumeric = Code.Ident("float")(cleaned)

                    Code
                      .block(
                        cleanedVar := s.dot(Code.Ident("replace"))(
                          Code.PyString("_"),
                          Code.PyString("")
                        ),
                        cleanedLowerVar := cleanedVar.dot(Code.Ident("lower"))()
                      )
                      .withValue(
                        Code.IfElse(
                          NonEmptyList.of(
                            (
                              posInf,
                              someValue(
                                Code.Ident("float")(Code.PyString("inf"))
                              )
                            ),
                            (
                              negInf,
                              someValue(
                                Code.Ident("float")(Code.PyString("-inf"))
                              )
                            ),
                            (
                              isNaN,
                              someValue(
                                Code.Ident("float")(Code.PyString("nan"))
                              )
                            ),
                            (nanByBits, someValue(nanByBitsValue)),
                            (isNumeric, someValue(parsedNumeric))
                          ),
                          noneValue
                        )
                      )
                  }
              }
            }
          }
      }

      private def arrayData(ary: Expression): Expression =
        ary.get(0)
      private def arrayOffset(ary: Expression): Expression =
        ary.get(1)
      private def arrayLen(ary: Expression): Expression =
        ary.get(2)
      private def selectItem(
          target: Expression,
          index: Expression
      ): Expression =
        Code.SelectItem(target, index)
      private def makeArray(
          data: Expression,
          offset: Expression,
          len: Expression
      ): Expression =
        Code.MakeTuple(
          Code.Ident("tuple")(data) :: offset :: len :: Nil
        )
      private val emptyArray: Expression =
        makeArray(Code.MakeList(Nil), Code.Const.Zero, Code.Const.Zero)

      // An array update reads the array in its bounds check, the copy
      // and the miss branch. Evaluate every operand once, in source order,
      // including the new item on a miss. Unbox an index only once too.
      private def arrayUpdateArgs(input: List[ValueLike], indexed: Boolean)(
          fn: List[Code.Ident] => Env[ValueLike]
      ): Env[ValueLike] =
        for {
          args <- input.traverse(_ => Env.newAssignableVar)
          setup <- args.zip(input).zipWithIndex.traverse {
            case ((name, arg), 1) if indexed =>
              Env.onLastM(arg)(unboxInt64).map(value => name := value)
            case ((name, arg), _) => Env.pure(name := arg)
          }
          result <- fn(args)
        } yield Code.blockFromList(setup).withValue(result)

      /** A new array made by copying the items of `ary` into a Python list,
        * changing that list in place with `update`, and freezing it.
        * `newSize` gives the length of the result from the length of `ary`.
        * `ary` is read more than once, so it must be a cheap expression.
        */
      private def updatedArrayCopy(
          ary: Expression,
          newSize: Expression => Expression
      )(update: Expression => Statement): Env[ValueLike] =
        (
          Env.newAssignableVar,
          Env.newAssignableVar,
          Env.newAssignableVar,
          Env.newAssignableVar
        ).mapN { (data, offset, size, copied) =>
          Code
            .block(
              data := arrayData(ary),
              offset := arrayOffset(ary),
              size := arrayLen(ary),
              copied := Code.Ident("list")(
                Code.SelectRange(
                  data,
                  Some(offset),
                  Some(offset.evalPlus(size))
                )
              ),
              update(copied)
            )
            .withValue(makeArray(copied, Code.Const.Zero, newSize(size)))
        }

      // Call a method of a Python list for its effect.
      private def listMethod(
          list: Expression,
          method: String,
          args: Expression*
      ): Statement =
        Code.Call(list.dot(Code.Ident(method))(args*))

      val results: Map[Bindable, (List[ValueLike] => Env[ValueLike], Int)] =
        Map(
          (
            PredefNames.add,
            (
              input => Env.onLast2(input.head, input.tail.head)(_.evalPlus(_)),
              2
            )
          ),
          (
            PredefNames.sub,
            (
              { input =>
                Env.onLast2(input.head, input.tail.head)(_.evalMinus(_))
              },
              2
            )
          ),
          (
            PredefNames.mul,
            (
              { input =>
                Env.onLast2(input.head, input.tail.head)(_.evalTimes(_))
              },
              2
            )
          ),
          (
            PredefNames.div,
            (
              { input =>
                Env.onLast2(input.head, input.tail.head) { (a, b) =>
                  Code
                    .Ternary(
                      Code.Op(a, Code.Const.Div, b),
                      b, // 0 is false in python
                      0
                    )
                    .simplify
                }
              },
              2
            )
          ),
          (
            PredefName.value("div_mod"),
            (
              { input =>
                Env.onLast2(input.head, input.tail.head) { (a, b) =>
                  val divExpr =
                    Code
                      .Ternary(
                        Code.Op(a, Code.Const.Div, b),
                        b, // 0 is false in python
                        0
                      )
                      .simplify
                  val modExpr =
                    Code
                      .Ternary(
                        Code.Op(a, Code.Const.Mod, b),
                        b, // 0 is false in python
                        a
                      )
                      .simplify
                  Code.MakeTuple(divExpr :: modExpr :: Nil)
                }
              },
              2
            )
          ),
          (
            PredefName.value("addf"),
            (
              input => Env.onLast2(input.head, input.tail.head)(_.evalPlus(_)),
              2
            )
          ),
          (
            PredefName.value("subf"),
            (
              { input =>
                Env.onLast2(input.head, input.tail.head)(_.evalMinus(_))
              },
              2
            )
          ),
          (
            PredefName.value("mulf"),
            (
              { input =>
                Env.onLast2(input.head, input.tail.head)(_.evalTimes(_))
              },
              2
            )
          ),
          (
            PredefName.value("divf"),
            (
              divFloatFn,
              2
            )
          ),
          (
            PredefName.value("mod_Int"),
            (
              { input =>
                Env.onLast2(input.head, input.tail.head) { (a, b) =>
                  Code
                    .Ternary(
                      Code.Op(a, Code.Const.Mod, b),
                      b, // 0 is false in python
                      a
                    )
                    .simplify
                }
              },
              2
            )
          ),
          (PredefNames.cmp_Int, (cmpFn, 2)),
          (
            PredefNames.eq_Int,
            (
              { input =>
                Env.onLast2(input.head, input.tail.head)(
                  _.eval(Code.Const.Eq, _)
                )
              },
              2
            )
          ),
          (PredefNames.cmp_Char, (cmpUtf32Fn, 2)),
          (
            PredefNames.eq_Char,
            (
              { input =>
                Env.onLast2(input.head, input.tail.head)(
                  _.eval(Code.Const.Eq, _)
                )
              },
              2
            )
          ),
          (PredefNames.cmp_Float64, (cmpFloatFn, 2)),
          (PredefNames.eq_Float64, (eqFloatFn, 2)),
          (
            PredefName.value("shift_left_Int"),
            (shiftFn(left = true), 2)
          ),
          (
            PredefNames.shift_right_Int,
            (shiftFn(left = false), 2)
          ),
          (
            PredefName.value("and_Int"),
            (
              { input =>
                Env.onLast2(input.head, input.tail.head)(
                  _.eval(Code.Const.BitwiseAnd, _)
                )
              },
              2
            )
          ),
          (
            PredefName.value("or_Int"),
            (
              { input =>
                Env.onLast2(input.head, input.tail.head)(
                  _.eval(Code.Const.BitwiseOr, _)
                )
              },
              2
            )
          ),
          (
            PredefName.value("xor_Int"),
            (
              { input =>
                Env.onLast2(input.head, input.tail.head)(
                  _.eval(Code.Const.BitwiseXor, _)
                )
              },
              2
            )
          ),
          (
            PredefName.value("not_Int"),
            (
              {
                // leverage not(x) == -1 - x
                input => Env.onLast(input.head)(Code.fromInt(-1).evalMinus(_))
              },
              2
            )
          ),
          (
            PredefName.value("popcount_Int"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).mapN { (tmpv, tmpcount) =>
                  Env.onLast(input.head) { a =>
                    val normalized = Code
                      .Ternary(
                        Code.Const.Zero.evalMinus(a).evalMinus(Code.Const.One),
                        a :< Code.Const.Zero,
                        a
                      )
                      .simplify
                    val useBuiltin =
                      tmpcount := tmpv.dot(Code.Ident("bit_count"))()
                    val fallback = Code.block(
                      tmpcount := Code.Const.Zero,
                      Code.While(
                        tmpv,
                        Code.block(
                          tmpv := tmpv.eval(
                            Code.Const.BitwiseAnd,
                            tmpv.evalMinus(Code.Const.One)
                          ),
                          tmpcount := tmpcount + 1
                        )
                      )
                    )
                    Code
                      .block(
                        tmpv := normalized,
                        Code.ifElseS(
                          Code.Ident("hasattr")(
                            tmpv,
                            Code.PyString("bit_count")
                          ),
                          useBuiltin,
                          fallback
                        )
                      )
                      .withValue(tmpcount)
                  }
                }.flatten
              },
              1
            )
          ),
          (
            PredefName.value("gcd_Int"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).mapN { (tmpa, tmpb, tmpc) =>
                  Env.onLast2(input.head, input.tail.head) { (a, b) =>
                    Code
                      .block(
                        tmpa := a,
                        tmpb := b,
                        Code.While(
                          tmpb,
                          Code.block(
                            tmpc := tmpb,
                            // we know b != 0 because we are in the while loop
                            /// b = a % b
                            tmpb := Code.Op(tmpa, Code.Const.Mod, tmpb),
                            tmpa := tmpc
                          )
                        )
                      )
                      .withValue(tmpa)
                  }
                }.flatten
              },
              2
            )
          ),
          (
            PredefNames.concat_String,
            (
              { input =>
                Env.onLastM(input.head) { listOfStrings =>
                  // convert to python list, then call "".join(seq)
                  Env.newAssignableVar
                    .flatMap { pyList =>
                      bosatsuListToPython(pyList, listOfStrings)
                        .map { loop =>
                          Code
                            .block(
                              pyList := Code.MakeList(Nil),
                              loop
                            )
                            .withValue {
                              Code.PyString("").dot(Code.Ident("join"))(pyList)
                            }
                        }
                    }
                }
              },
              1
            )
          ),
          (
            PredefName.value("length_String"),
            (
              { input =>
                Env.onLast(input.head)(_.len())
              },
              1
            )
          ),
          (
            PredefName.value("int_to_String"),
            (
              { input =>
                Env.onLastM(input.head) {
                  case Code.PyInt(i) => Env.pure(Code.PyString(i.toString))
                  case i             => intToStringHelper.map(_(i))
                }
              },
              1
            )
          ),
          (
            PredefName.value("string_to_Int"),
            (
              { input =>
                Env.onLastM(input.head) {
                  case Code.PyString(str) =>
                    // a literal is parsed now, by the rule the JVM uses
                    Env.pure(PredefImpl.parseDecimalInt(str) match {
                      case Some(bi) =>
                        Code.MakeTuple(Code.Const.One :: Code.PyInt(bi) :: Nil)
                      case None =>
                        Code.MakeTuple(Code.Const.Zero :: Nil)
                    })
                  case s =>
                    stringToIntHelper.map(_(s))
                }
              },
              1
            )
          ),
          (
            PredefNames.char_to_String,
            // we encode chars as strings so this is just identity
            ({ input => Env.envMonad.pure(input.head) }, 1)
          ),
          (
            PredefName.value("char_to_Int"),
            (
              { input =>
                structModule.flatMap { struct =>
                  Env.onLast(input.head) { c =>
                    struct
                      .dot(Code.Ident("unpack"))(
                        Code.PyString(">I"),
                        utf32Bytes(c)
                      )
                      .get(0)
                  }
                }
              },
              1
            )
          ),
          (
            PredefName.value("char_List_to_String"),
            (
              { input =>
                Env.onLastM(input.head) { listOfChars =>
                  // convert to python list, then call "".join(seq)
                  Env.newAssignableVar
                    .flatMap { pyList =>
                      bosatsuListToPython(pyList, listOfChars)
                        .map { loop =>
                          Code
                            .block(
                              pyList := Code.MakeList(Nil),
                              loop
                            )
                            .withValue {
                              Code.PyString("").dot(Code.Ident("join"))(pyList)
                            }
                        }
                    }
                }
              },
              1
            )
          ),
          (
            PredefName.value("int_to_Char"),
            (
              { input =>
                structModule.flatMap { struct =>
                  Env.onLast(input.head) { cp =>
                    val nonNegative = !(cp :< Code.Const.Zero)
                    val belowUnicodeLimit = cp :< Code.fromInt(0x110000)
                    val inSurrogateRange =
                      (!(cp :< Code.fromInt(0xd800)))
                        .evalAnd(cp :< Code.fromInt(0xe000))
                    val valid =
                      nonNegative
                        .evalAnd(belowUnicodeLimit)
                        .evalAnd(
                          !inSurrogateRange
                        )
                    val ch =
                      struct
                        .dot(Code.Ident("pack"))(Code.PyString(">I"), cp)
                        .dot(Code.Ident("decode"))(Code.PyString("utf-32-be"))
                    Code.Ternary(
                      Code.MakeTuple(Code.Const.One :: ch :: Nil),
                      valid,
                      Code.MakeTuple(Code.Const.Zero :: Nil)
                    )
                  }
                }
              },
              1
            )
          ),
          (
            PredefName.value("trace"),
            (
              { input =>
                Env.onLast2(input.head, input.tail.head) { (msg, i) =>
                  Code
                    .Call(Code.Apply(Code.Ident("print"), msg :: i :: Nil))
                    .withValue(i)
                }
              },
              2
            )
          ),
          (
            PredefNames.partition_String,
            (
              { input =>
                Env.newAssignableVar
                  .flatMap { res =>
                    Env.onLast2(input.head, input.tail.head) { (str, sep) =>
                      // if sep == "": None
                      // else:
                      //   (a, s1, b) = str.partition(sep)
                      //   if s1: (1, (a, b))
                      //   else: (0, )
                      val a = res.get(0)
                      val s1 = res.get(1)
                      val b = res.get(2)
                      val success = Code.MakeTuple(
                        Code.fromInt(1) ::
                          Code.MakeTuple(a :: b :: Nil) ::
                          Nil
                      )
                      val fail = Code.MakeTuple(Code.fromInt(0) :: Nil)
                      val nonEmpty =
                        (res := str.dot(Code.Ident("partition"))(sep))
                          .withValue(Code.Ternary(success, s1, fail))

                      Code.IfElse(NonEmptyList.one((sep, nonEmpty)), fail)
                    }
                  }
              },
              2
            )
          ),
          (
            PredefNames.rpartition_String,
            (
              { input =>
                Env.newAssignableVar
                  .flatMap { res =>
                    Env.onLast2(input.head, input.tail.head) { (str, sep) =>
                      // (a, s1, b) = str.partition(sep)
                      // if s1: (1, (a, b))
                      // else: (0, )
                      val a = res.get(0)
                      val s1 = res.get(1)
                      val b = res.get(2)
                      val success = Code.MakeTuple(
                        Code.fromInt(1) ::
                          Code.MakeTuple(a :: b :: Nil) ::
                          Nil
                      )
                      val fail = Code.MakeTuple(Code.fromInt(0) :: Nil)
                      val nonEmpty =
                        (res := str.dot(Code.Ident("rpartition"))(sep))
                          .withValue(Code.Ternary(success, s1, fail))

                      Code.IfElse(NonEmptyList.one((sep, nonEmpty)), fail)
                    }
                  }
              },
              2
            )
          ),
          (
            PredefNames.uncons_String,
            (
              { input =>
                Env.onLast(input.head) { str =>
                  val success = Code.MakeTuple(
                    Code.fromInt(1) ::
                      Code.MakeTuple(
                        str.get(0) ::
                          Code.SelectRange(str, Some(Code.Const.One), None) ::
                          Nil
                      ) ::
                      Nil
                  )
                  val fail = Code.MakeTuple(Code.fromInt(0) :: Nil)
                  Code.Ternary(success, str, fail)
                }
              },
              1
            )
          ),
          (
            PredefNames.tail_or_empty_String,
            (
              { input =>
                Env.onLast(input.head) { str =>
                  Code.SelectRange(str, Some(Code.Const.One), None)
                }
              },
              1
            )
          ),
          (PredefNames.cmp_String, (cmpStringFn, 2))
        )

      val arrayResults
          : Map[Bindable, (List[ValueLike] => Env[ValueLike], Int)] =
        Map(
          (
            ReservedPackage.Array.value("empty_Array"),
            ((_: List[ValueLike]) => Env.pure(emptyArray), 0)
          ),
          (
            ReservedPackage.Array.value("tabulate_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap { case (size, data, idx) =>
                  Env.onLastsM(input) {
                    case n :: fn :: Nil =>
                      unboxInt64(n).flatMap { n1 =>
                        boxInt64(idx).map { idx64 =>
                          // Python lists have no length limit short of
                          // memory, so only a count of zero or less is
                          // empty.
                          val valid = size :> Code.Const.Zero
                          val tabulated = Code
                            .block(
                              data := Code.MakeList(Code.Const.Zero :: Nil)
                                .evalTimes(size),
                              idx := Code.Const.Zero,
                              Code.While(
                                idx :< size,
                                Code.block(
                                  selectItem(data, idx) := fn(idx64),
                                  idx := idx + 1
                                )
                              )
                            )
                            .withValue(
                              makeArray(data, Code.Const.Zero, size)
                            )
                          Code
                            .block(size := n1)
                            .withValue(
                              Code.IfElse(
                                NonEmptyList.one((valid, tabulated)),
                                emptyArray
                              )
                            )
                        }
                      }
                    case other =>
                      // $COVERAGE-OFF$
                      throw new IllegalStateException(
                        s"expected arity 2 got: $other"
                      )
                    // $COVERAGE-ON$
                  }
                }
              },
              2
            )
          ),
          (
            ReservedPackage.Array.value("list_to_Array"),
            (
              { input =>
                Env.newAssignableVar.flatMap { pyList =>
                  Env.onLastM(input.head) { bList =>
                    bosatsuListToPython(pyList, bList).map { loop =>
                      Code
                        .block(
                          pyList := Code.MakeList(Nil),
                          loop
                        )
                        .withValue(
                          makeArray(pyList, Code.Const.Zero, pyList.len())
                        )
                    }
                  }
                }
              },
              1
            )
          ),
          (
            ReservedPackage.Array.value("array_to_List"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap { case (data, offset, size, idx, res) =>
                  Env.onLast(input.head) { ary =>
                    Code
                      .block(
                        data := arrayData(ary),
                        offset := arrayOffset(ary),
                        size := arrayLen(ary),
                        idx := (offset + size).evalMinus(Code.Const.One),
                        res := emptyList,
                        Code.While(
                          !(idx :< offset),
                          Code.block(
                            res := consList(selectItem(data, idx), res),
                            idx := idx.evalMinus(Code.Const.One)
                          )
                        )
                      )
                      .withValue(res)
                  }
                }
              },
              1
            )
          ),
          (
            ReservedPackage.Array.value("length_Array"),
            (
              { input =>
                Env.onLastM(input.head)(ary => boxInt64(arrayLen(ary)))
              },
              1
            )
          ),
          (
            ReservedPackage.Array.value("char_Array_to_String"),
            (
              { input =>
                Env.onLast(input.head) { ary =>
                  val start = arrayOffset(ary)
                  val end = start.evalPlus(arrayLen(ary))
                  val chars = Code.SelectRange(
                    arrayData(ary),
                    Some(start),
                    Some(end)
                  )
                  Code.PyString("").dot(Code.Ident("join"))(chars)
                }
              },
              1
            )
          ),
          (
            ReservedPackage.Array.value("get_map_Array"),
            (
              { input =>
                Env.onLastsM(input) {
                  case ary :: idx :: default :: fn :: Nil =>
                    unboxInt64(idx).map { idx1 =>
                      val valid =
                        (!(idx1 :< Code.Const.Zero))
                          .evalAnd(idx1 :< arrayLen(ary))
                      val item =
                        selectItem(
                          arrayData(ary),
                          arrayOffset(ary).evalPlus(idx1)
                        )
                      Code.IfElse(
                        NonEmptyList.one((valid, fn(item))),
                        default(idx1)
                      )
                    }
                  case other =>
                    // $COVERAGE-OFF$
                    throw new IllegalStateException(
                      s"expected arity 4 got: $other"
                    )
                  // $COVERAGE-ON$
                }
              },
              4
            )
          ),
          (
            ReservedPackage.Array.value("get_or_Array"),
            (
              { input =>
                Env.onLastsM(input) {
                  case ary :: idx :: default :: Nil =>
                    unboxInt64(idx).map { idx1 =>
                      val valid =
                        (!(idx1 :< Code.Const.Zero))
                          .evalAnd(idx1 :< arrayLen(ary))
                      val item =
                        selectItem(
                          arrayData(ary),
                          arrayOffset(ary).evalPlus(idx1)
                        )
                      Code.IfElse(
                        NonEmptyList.one((valid, item)),
                        default(idx)
                      )
                    }
                  case other =>
                    // $COVERAGE-OFF$
                    throw new IllegalStateException(
                      s"expected arity 3 got: $other"
                    )
                  // $COVERAGE-ON$
                }
              },
              3
            )
          ),
          (
            ReservedPackage.Array.value("foldl_with_index_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap { case (data, offset, size, idx, acc) =>
                  Env.onLastsM(input) {
                    case ary :: init :: fn :: Nil =>
                      boxInt64(idx).map { idx64 =>
                        Code
                          .block(
                            data := arrayData(ary),
                            offset := arrayOffset(ary),
                            size := arrayLen(ary),
                            idx := Code.Const.Zero,
                            acc := init,
                            Code.While(
                              idx :< size,
                              Code.block(
                                acc := fn(
                                  acc,
                                  selectItem(data, offset.evalPlus(idx)),
                                  idx64
                                ),
                                idx := idx + 1
                              )
                            )
                          )
                          .withValue(acc)
                      }
                    case other =>
                      // $COVERAGE-OFF$
                      throw new IllegalStateException(
                        s"expected arity 3 got: $other"
                      )
                    // $COVERAGE-ON$
                  }
                }
              },
              3
            )
          ),
          (
            ReservedPackage.Array.value("foldl_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap { case (data, offset, size, idx, acc) =>
                  Env.onLasts(input) {
                    case ary :: init :: fn :: Nil =>
                      Code
                        .block(
                          data := arrayData(ary),
                          offset := arrayOffset(ary),
                          size := arrayLen(ary),
                          idx := Code.Const.Zero,
                          acc := init,
                          Code.While(
                            idx :< size,
                            Code.block(
                              acc := fn(
                                acc,
                                selectItem(data, offset.evalPlus(idx))
                              ),
                              idx := idx + 1
                            )
                          )
                        )
                        .withValue(acc)
                    case other =>
                      // $COVERAGE-OFF$
                      throw new IllegalStateException(
                        s"expected arity 3 got: $other"
                      )
                    // $COVERAGE-ON$
                  }
                }
              },
              3
            )
          ),
          (
            ReservedPackage.Array.value("foldr_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap { case (data, offset, size, idx, acc) =>
                  Env.onLasts(input) {
                    case ary :: fn :: init :: Nil =>
                      Code
                        .block(
                          data := arrayData(ary),
                          offset := arrayOffset(ary),
                          size := arrayLen(ary),
                          idx := size.evalMinus(Code.Const.One),
                          acc := init,
                          Code.While(
                            !(idx :< Code.Const.Zero),
                            Code.block(
                              acc := fn(
                                selectItem(data, offset.evalPlus(idx)),
                                acc
                              ),
                              idx := idx.evalMinus(Code.Const.One)
                            )
                          )
                        )
                        .withValue(acc)
                    case other =>
                      // $COVERAGE-OFF$
                      throw new IllegalStateException(
                        s"expected arity 3 got: $other"
                      )
                    // $COVERAGE-ON$
                  }
                }
              },
              3
            )
          ),
          (
            ReservedPackage.Array.value("map_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap { case (data, offset, size, idx, out) =>
                  Env.onLasts(input) {
                    case ary :: fn :: Nil =>
                      Code
                        .block(
                          data := arrayData(ary),
                          offset := arrayOffset(ary),
                          size := arrayLen(ary),
                          out := Code.MakeList(Code.Const.Zero :: Nil)
                            .evalTimes(size),
                          idx := Code.Const.Zero,
                          Code.While(
                            idx :< size,
                            Code.block(
                              selectItem(out, idx) := fn(
                                selectItem(data, offset.evalPlus(idx))
                              ),
                              idx := idx + 1
                            )
                          )
                        )
                        .withValue(makeArray(out, Code.Const.Zero, size))
                    case other =>
                      // $COVERAGE-OFF$
                      throw new IllegalStateException(
                        s"expected arity 2 got: $other"
                      )
                    // $COVERAGE-ON$
                  }
                }
              },
              2
            )
          ),
          (
            ReservedPackage.Array.value("map_with_index_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap { case (data, offset, size, idx, out) =>
                  Env.onLastsM(input) {
                    case ary :: fn :: Nil =>
                      boxInt64(idx).map { idx64 =>
                        Code
                          .block(
                            data := arrayData(ary),
                            offset := arrayOffset(ary),
                            size := arrayLen(ary),
                            out := Code.MakeList(Code.Const.Zero :: Nil)
                              .evalTimes(size),
                            idx := Code.Const.Zero,
                            Code.While(
                              idx :< size,
                              Code.block(
                                selectItem(out, idx) := fn(
                                  selectItem(data, offset.evalPlus(idx)),
                                  idx64
                                ),
                                idx := idx + 1
                              )
                            )
                          )
                          .withValue(makeArray(out, Code.Const.Zero, size))
                      }
                    case other =>
                      // $COVERAGE-OFF$
                      throw new IllegalStateException(
                        s"expected arity 2 got: $other"
                      )
                    // $COVERAGE-ON$
                  }
                }
              },
              2
            )
          ),
          (
            ReservedPackage.Array.value("filter_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap { case (data, offset, size, idx, out, item) =>
                  Env.onLasts(input) {
                    case ary :: fn :: Nil =>
                      Code
                        .block(
                          data := arrayData(ary),
                          offset := arrayOffset(ary),
                          size := arrayLen(ary),
                          out := Code.MakeList(Nil),
                          idx := Code.Const.Zero,
                          Code.While(
                            idx :< size,
                            Code.block(
                              item := selectItem(data, offset.evalPlus(idx)),
                              Code.ifElseS(
                                fn(item),
                                Code.Call(out.dot(Code.Ident("append"))(item)),
                                Code.pass
                              ),
                              idx := idx + 1
                            )
                          )
                        )
                        .withValue(makeArray(out, Code.Const.Zero, out.len()))
                    case other =>
                      // $COVERAGE-OFF$
                      throw new IllegalStateException(
                        s"expected arity 2 got: $other"
                      )
                    // $COVERAGE-ON$
                  }
                }
              },
              2
            )
          ),
          (
            ReservedPackage.Array.value("flat_map_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap {
                  case (
                        data,
                        offset,
                        size,
                        idx,
                        total,
                        parts,
                        item,
                        part,
                        out,
                        write,
                        partIdx,
                        partData,
                        partOffset,
                        partLen,
                        innerIdx
                      ) =>
                    Env.onLasts(input) {
                      case ary :: fn :: Nil =>
                        Code
                          .block(
                            data := arrayData(ary),
                            offset := arrayOffset(ary),
                            size := arrayLen(ary),
                            idx := Code.Const.Zero,
                            total := Code.Const.Zero,
                            parts := Code.MakeList(Nil),
                            Code.While(
                              idx :< size,
                              Code.block(
                                item := selectItem(data, offset.evalPlus(idx)),
                                part := fn(item),
                                Code.Call(
                                  parts.dot(Code.Ident("append"))(part)
                                ),
                                total := total.evalPlus(arrayLen(part)),
                                idx := idx + 1
                              )
                            ),
                            out := Code.MakeList(Code.Const.Zero :: Nil)
                              .evalTimes(total),
                            write := Code.Const.Zero,
                            partIdx := Code.Const.Zero,
                            Code.While(
                              partIdx :< parts.len(),
                              Code.block(
                                part := selectItem(parts, partIdx),
                                partData := arrayData(part),
                                partOffset := arrayOffset(part),
                                partLen := arrayLen(part),
                                innerIdx := Code.Const.Zero,
                                Code.While(
                                  innerIdx :< partLen,
                                  Code.block(
                                    selectItem(
                                      out,
                                      write.evalPlus(innerIdx)
                                    ) := selectItem(
                                      partData,
                                      partOffset.evalPlus(innerIdx)
                                    ),
                                    innerIdx := innerIdx + 1
                                  )
                                ),
                                write := write.evalPlus(partLen),
                                partIdx := partIdx + 1
                              )
                            )
                          )
                          .withValue(makeArray(out, Code.Const.Zero, total))
                      case other =>
                        // $COVERAGE-OFF$
                        throw new IllegalStateException(
                          s"expected arity 2 got: $other"
                        )
                      // $COVERAGE-ON$
                    }
                }
              },
              2
            )
          ),
          (
            ReservedPackage.Array.value("zip_map_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap {
                  case (leftData, leftOffset, rightData, rightOffset, pairLen, idx, out, rightSize) =>
                    Env.onLasts(input) {
                      case left :: right :: fn :: Nil =>
                        val leftSize = arrayLen(left)
                        val minSize = Code.Ternary(leftSize, leftSize :< rightSize, rightSize)
                        Code
                          .block(
                            leftData := arrayData(left),
                            leftOffset := arrayOffset(left),
                            rightData := arrayData(right),
                            rightOffset := arrayOffset(right),
                            rightSize := arrayLen(right),
                            pairLen := minSize,
                            out := Code.MakeList(Code.Const.Zero :: Nil)
                              .evalTimes(pairLen),
                            idx := Code.Const.Zero,
                            Code.While(
                              idx :< pairLen,
                              Code.block(
                                selectItem(out, idx) := fn(
                                  selectItem(leftData, leftOffset.evalPlus(idx)),
                                  selectItem(rightData, rightOffset.evalPlus(idx))
                                ),
                                idx := idx + 1
                              )
                            )
                          )
                          .withValue(makeArray(out, Code.Const.Zero, pairLen))
                      case other =>
                        // $COVERAGE-OFF$
                        throw new IllegalStateException(
                          s"expected arity 3 got: $other"
                        )
                      // $COVERAGE-ON$
                    }
                }
              },
              3
            )
          ),
          (
            ReservedPackage.Array.value("zip_foldl_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap {
                  case (leftData, leftOffset, rightData, rightOffset, pairLen, idx, acc, rightSize) =>
                    Env.onLasts(input) {
                      case left :: right :: init :: fn :: Nil =>
                        val leftSize = arrayLen(left)
                        val minSize = Code.Ternary(leftSize, leftSize :< rightSize, rightSize)
                        Code
                          .block(
                            leftData := arrayData(left),
                            leftOffset := arrayOffset(left),
                            rightData := arrayData(right),
                            rightOffset := arrayOffset(right),
                            rightSize := arrayLen(right),
                            pairLen := minSize,
                            idx := Code.Const.Zero,
                            acc := init,
                            Code.While(
                              idx :< pairLen,
                              Code.block(
                                acc := fn(
                                  acc,
                                  selectItem(leftData, leftOffset.evalPlus(idx)),
                                  selectItem(rightData, rightOffset.evalPlus(idx))
                                ),
                                idx := idx + 1
                              )
                            )
                          )
                          .withValue(acc)
                      case other =>
                        // $COVERAGE-OFF$
                        throw new IllegalStateException(
                          s"expected arity 4 got: $other"
                        )
                      // $COVERAGE-ON$
                    }
                }
              },
              4
            )
          ),
          (
            ReservedPackage.Array.value("zip_sumf_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap {
                  case (leftData, leftOffset, rightData, rightOffset, pairLen, idx, acc, rightSize) =>
                    Env.onLasts(input) {
                      case left :: right :: fn :: Nil =>
                        val leftSize = arrayLen(left)
                        val minSize = Code.Ternary(leftSize, leftSize :< rightSize, rightSize)
                        Code
                          .block(
                            leftData := arrayData(left),
                            leftOffset := arrayOffset(left),
                            rightData := arrayData(right),
                            rightOffset := arrayOffset(right),
                            rightSize := arrayLen(right),
                            pairLen := minSize
                          )
                          .withValue(
                            Code.IfElse(
                              NonEmptyList.one(
                                (
                                  pairLen :> Code.Const.Zero,
                                  Code
                                    .block(
                                      idx := Code.Const.One,
                                      acc := fn(
                                        selectItem(leftData, leftOffset),
                                        selectItem(rightData, rightOffset)
                                      ),
                                      Code.While(
                                        idx :< pairLen,
                                        Code.block(
                                          acc := acc.evalPlus(
                                            fn(
                                              selectItem(
                                                leftData,
                                                leftOffset.evalPlus(idx)
                                              ),
                                              selectItem(
                                                rightData,
                                                rightOffset.evalPlus(idx)
                                              )
                                            )
                                          ),
                                          idx := idx + 1
                                        )
                                      )
                                    )
                                    .withValue(acc)
                                )
                              ),
                              Code.PyFloat(0.0)
                            )
                          )
                      case other =>
                        // $COVERAGE-OFF$
                        throw new IllegalStateException(
                          s"expected arity 3 got: $other"
                        )
                      // $COVERAGE-ON$
                    }
                }
              },
              3
            )
          ),
          (
            ReservedPackage.Array.value("sumf_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap { case (data, offset, size, idx, acc) =>
                  Env.onLast(input.head) { ary =>
                    Code
                      .block(
                        data := arrayData(ary),
                        offset := arrayOffset(ary),
                        size := arrayLen(ary)
                      )
                      .withValue(
                        Code.IfElse(
                          NonEmptyList.one(
                            (
                              size :> Code.Const.Zero,
                              Code
                                .block(
                                  idx := Code.Const.One,
                                  acc := selectItem(data, offset),
                                  Code.While(
                                    idx :< size,
                                    Code.block(
                                      acc := acc.evalPlus(
                                        selectItem(data, offset.evalPlus(idx))
                                      ),
                                      idx := idx + 1
                                    )
                                  )
                                )
                                .withValue(acc)
                            )
                          ),
                          Code.PyFloat(0.0)
                        )
                      )
                  }
                }
              },
              1
            )
          ),
          (
            ReservedPackage.Array.value("sumsqf_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap { case (data, offset, size, idx, acc, item) =>
                  Env.onLast(input.head) { ary =>
                    Code
                      .block(
                        data := arrayData(ary),
                        offset := arrayOffset(ary),
                        size := arrayLen(ary)
                      )
                      .withValue(
                        Code.IfElse(
                          NonEmptyList.one(
                            (
                              size :> Code.Const.Zero,
                              Code
                                .block(
                                  item := selectItem(data, offset),
                                  idx := Code.Const.One,
                                  acc := item.evalTimes(item),
                                  Code.While(
                                    idx :< size,
                                    Code.block(
                                      item := selectItem(data, offset.evalPlus(idx)),
                                      acc := acc.evalPlus(item.evalTimes(item)),
                                      idx := idx + 1
                                    )
                                  )
                                )
                                .withValue(acc)
                            )
                          ),
                          Code.PyFloat(0.0)
                        )
                      )
                  }
                }
              },
              1
            )
          ),
          (
            ReservedPackage.Array.value("dotf_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap {
                  case (leftData, leftOffset, rightData, rightOffset, pairLen, idx, acc, item, rightSize) =>
                    Env.onLasts(input) {
                      case left :: right :: Nil =>
                        val leftSize = arrayLen(left)
                        val minSize = Code.Ternary(leftSize, leftSize :< rightSize, rightSize)
                        Code
                          .block(
                            leftData := arrayData(left),
                            leftOffset := arrayOffset(left),
                            rightData := arrayData(right),
                            rightOffset := arrayOffset(right),
                            rightSize := arrayLen(right),
                            pairLen := minSize
                          )
                          .withValue(
                            Code.IfElse(
                              NonEmptyList.one(
                                (
                                  pairLen :> Code.Const.Zero,
                                  Code
                                    .block(
                                      item := selectItem(leftData, leftOffset),
                                      idx := Code.Const.One,
                                      acc := item.evalTimes(
                                        selectItem(rightData, rightOffset)
                                      ),
                                      Code.While(
                                        idx :< pairLen,
                                        Code.block(
                                          item := selectItem(
                                            leftData,
                                            leftOffset.evalPlus(idx)
                                          ),
                                          acc := acc.evalPlus(
                                            item.evalTimes(
                                              selectItem(
                                                rightData,
                                                rightOffset.evalPlus(idx)
                                              )
                                            )
                                          ),
                                          idx := idx + 1
                                        )
                                      )
                                    )
                                    .withValue(acc)
                                )
                              ),
                              Code.PyFloat(0.0)
                            )
                          )
                      case other =>
                        // $COVERAGE-OFF$
                        throw new IllegalStateException(
                          s"expected arity 2 got: $other"
                        )
                      // $COVERAGE-ON$
                    }
                }
              },
              2
            )
          ),
          (
            ReservedPackage.Array.value("set_or_self_Array"),
            (
              { input =>
                arrayUpdateArgs(input, indexed = true) {
                  case ary :: idx :: value :: Nil =>
                    updatedArrayCopy(ary, size => size) { copied =>
                      selectItem(copied, idx) := value
                    }.map { updated =>
                      val valid =
                        (!(idx :< Code.Const.Zero))
                          .evalAnd(idx :< arrayLen(ary))
                      Code.IfElse(NonEmptyList.one((valid, updated)), ary)
                    }
                  case other =>
                    // $COVERAGE-OFF$
                    throw new IllegalStateException(
                      s"expected arity 3 got: $other"
                    )
                  // $COVERAGE-ON$
                }
              },
              3
            )
          ),
          (
            ReservedPackage.Array.value("insert_or_self_Array"),
            (
              { input =>
                arrayUpdateArgs(input, indexed = true) {
                  case ary :: idx :: value :: Nil =>
                    updatedArrayCopy(ary, _ + 1) { copied =>
                      listMethod(copied, "insert", idx, value)
                    }.map { updated =>
                      // The length is a valid index here: it appends.
                      val valid =
                        (!(idx :< Code.Const.Zero))
                          .evalAnd(!(idx :> arrayLen(ary)))
                      Code.IfElse(NonEmptyList.one((valid, updated)), ary)
                    }
                  case other =>
                    // $COVERAGE-OFF$
                    throw new IllegalStateException(
                      s"expected arity 3 got: $other"
                    )
                  // $COVERAGE-ON$
                }
              },
              3
            )
          ),
          (
            ReservedPackage.Array.value("remove_or_self_Array"),
            (
              { input =>
                arrayUpdateArgs(input, indexed = true) {
                  case ary :: idx :: Nil =>
                    updatedArrayCopy(ary, _.evalMinus(Code.Const.One)) { copied =>
                      listMethod(copied, "pop", idx)
                    }.map { updated =>
                      val valid =
                        (!(idx :< Code.Const.Zero))
                          .evalAnd(idx :< arrayLen(ary))
                      Code.IfElse(NonEmptyList.one((valid, updated)), ary)
                    }
                  case other =>
                    // $COVERAGE-OFF$
                    throw new IllegalStateException(
                      s"expected arity 2 got: $other"
                    )
                  // $COVERAGE-ON$
                }
              },
              2
            )
          ),
          (
            ReservedPackage.Array.value("append_Array"),
            (
              { input =>
                arrayUpdateArgs(input, indexed = false) {
                  case ary :: value :: Nil =>
                    updatedArrayCopy(ary, _ + 1) { copied =>
                      listMethod(copied, "append", value)
                    }
                  case other =>
                    // $COVERAGE-OFF$
                    throw new IllegalStateException(
                      s"expected arity 2 got: $other"
                    )
                  // $COVERAGE-ON$
                }
              },
              2
            )
          ),
          (
            ReservedPackage.Array.value("sort_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap {
                  case (data, offset, size, items, i, j, curr) =>
                    Env.onLasts(input) {
                      case ary :: cmp :: Nil =>
                        val itemAtJ = selectItem(items, j)
                        val itemCmpCurr =
                          cmp(itemAtJ, curr) =:= Code.fromInt(2)
                        Code
                          .block(
                            data := arrayData(ary),
                            offset := arrayOffset(ary),
                            size := arrayLen(ary),
                            items := Code.Ident("list")(
                              Code.SelectRange(
                                data,
                                Some(offset),
                                Some(offset.evalPlus(size))
                              )
                            ),
                            i := Code.Const.One,
                            Code.While(
                              i :< size,
                              Code.block(
                                curr := selectItem(items, i),
                                j := i.evalMinus(Code.Const.One),
                                Code.While(
                                  (!(j :< Code.Const.Zero))
                                    .evalAnd(itemCmpCurr),
                                  Code.block(
                                    selectItem(items, j + 1) := itemAtJ,
                                    j := j.evalMinus(Code.Const.One)
                                  )
                                ),
                                selectItem(items, j + 1) := curr,
                                i := i + 1
                              )
                            )
                          )
                          .withValue(makeArray(items, Code.Const.Zero, size))
                      case other =>
                        // $COVERAGE-OFF$
                        throw new IllegalStateException(
                          s"expected arity 2 got: $other"
                        )
                      // $COVERAGE-ON$
                    }
                }
              },
              2
            )
          ),
          (
            ReservedPackage.Array.value("concat_all_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap {
                  case (
                        parts,
                        current,
                        total,
                        data,
                        write,
                        partIdx,
                        part,
                        partData,
                        partOffset,
                        partLen,
                        idx
                      ) =>
                    Env.onLast(input.head) { arrays =>
                      Code
                        .block(
                          parts := Code.MakeList(Nil),
                          current := arrays,
                          total := Code.Const.Zero,
                          Code.While(
                            isNonEmpty(current),
                            Code.block(
                              part := headList(current),
                              current := tailList(current),
                              Code.Call(
                                parts.dot(Code.Ident("append"))(part)
                              ),
                              total := total.evalPlus(arrayLen(part))
                            )
                          ),
                          data := Code.MakeList(Code.Const.Zero :: Nil)
                            .evalTimes(total),
                          write := Code.Const.Zero,
                          partIdx := Code.Const.Zero,
                          Code.While(
                            partIdx :< parts.len(),
                            Code.block(
                              part := selectItem(parts, partIdx),
                              partData := arrayData(part),
                              partOffset := arrayOffset(part),
                              partLen := arrayLen(part),
                              idx := Code.Const.Zero,
                              Code.While(
                                idx :< partLen,
                                Code.block(
                                  selectItem(data, write.evalPlus(idx)) :=
                                    selectItem(
                                      partData,
                                      partOffset.evalPlus(idx)
                                    ),
                                  idx := idx + 1
                                )
                              ),
                              write := write.evalPlus(partLen),
                              partIdx := partIdx + 1
                            )
                          )
                        )
                        .withValue(makeArray(data, Code.Const.Zero, total))
                    }
                }
              },
              1
            )
          ),
          (
            ReservedPackage.Array.value("slice_Array"),
            (
              { input =>
                (
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar,
                  Env.newAssignableVar
                ).tupled.flatMap { case (data, offset, size, start1, end1) =>
                  Env.onLastsM(input) {
                    case ary :: start :: end :: Nil =>
                      (unboxInt64(start), unboxInt64(end)).mapN {
                        (startExpr, endExpr) =>
                          val nonNegStart = !(start1 :< Code.Const.Zero)
                          val nonNegEnd = !(end1 :< Code.Const.Zero)
                          val ordered = !(start1 :> end1)
                          val endInRange = !(end1 :> size)
                          val sliceLen = end1.evalMinus(start1)
                          val valid = nonNegStart
                            .evalAnd(nonNegEnd)
                            .evalAnd(ordered)
                            .evalAnd(endInRange)
                            .evalAnd(sliceLen :> Code.Const.Zero)

                          val sliced = makeArray(
                            data,
                            offset.evalPlus(start1),
                            sliceLen
                          )
                          Code
                            .block(
                              data := arrayData(ary),
                              offset := arrayOffset(ary),
                              size := arrayLen(ary),
                              start1 := Code.Ternary(
                                Code.Const.Zero,
                                startExpr :< Code.Const.Zero,
                                startExpr
                              ),
                              end1 := Code.Ternary(
                                size,
                                endExpr :> size,
                                endExpr
                              )
                            )
                            .withValue(
                              Code.IfElse(
                                NonEmptyList.one((valid, sliced)),
                                emptyArray
                              )
                            )
                      }
                    case other =>
                      // $COVERAGE-OFF$
                      throw new IllegalStateException(
                        s"expected arity 3 got: $other"
                      )
                    // $COVERAGE-ON$
                  }
                }
              },
              3
            )
          )
        )

      val floatResults
          : Map[Bindable, (List[ValueLike] => Env[ValueLike], Int)] =
        Map(
          (ReservedPackage.Float64.value("abs"), (unaryMath("fabs"), 1)),
          (ReservedPackage.Float64.value("acos"), (acosFn, 1)),
          (ReservedPackage.Float64.value("asin"), (asinFn, 1)),
          (ReservedPackage.Float64.value("atan"), (unaryMath("atan"), 1)),
          (ReservedPackage.Float64.value("atan2"), (binaryMath("atan2"), 2)),
          (ReservedPackage.Float64.value("ceil"), (ceilFn, 1)),
          (ReservedPackage.Float64.value("cos"), (cosFn, 1)),
          (ReservedPackage.Float64.value("cosh"), (coshFn, 1)),
          (ReservedPackage.Float64.value("exp"), (expFn, 1)),
          (ReservedPackage.Float64.value("floor"), (floorFn, 1)),
          (ReservedPackage.Float64.value("hypot"), (binaryMath("hypot"), 2)),
          (ReservedPackage.Float64.value("log"), (logFn, 1)),
          (ReservedPackage.Float64.value("log10"), (log10Fn, 1)),
          (ReservedPackage.Float64.value("pow"), (powFn, 2)),
          (ReservedPackage.Float64.value("sin"), (sinFn, 1)),
          (ReservedPackage.Float64.value("sinh"), (sinhFn, 1)),
          (ReservedPackage.Float64.value("sqrt"), (sqrtFn, 1)),
          (ReservedPackage.Float64.value("tan"), (tanFn, 1)),
          (ReservedPackage.Float64.value("tanh"), (unaryMath("tanh"), 1)),
          (
            ReservedPackage.Float64.value("copy_sign"),
            (binaryMath("copysign"), 2)
          ),
          (ReservedPackage.Float64.value("is_nan"), (unaryMath("isnan"), 1)),
          (
            ReservedPackage.Float64.value("is_infinite"),
            (unaryMath("isinf"), 1)
          ),
          (
            ReservedPackage.Float64.value("float64_to_String"),
            (floatToStringFn, 1)
          ),
          (
            ReservedPackage.Float64.value("string_to_Float64"),
            (stringToFloatFn, 1)
          ),
          (
            ReservedPackage.Float64.value("int_bits_to_Float64"),
            (intBitsToFloatFn, 1)
          ),
          (
            ReservedPackage.Float64.value("float64_bits_to_Int"),
            (floatBitsToIntFn, 1)
          ),
          (
            ReservedPackage.Float64.value("float32_bits_to_Float64"),
            (intBits32ToFloatFn, 1)
          ),
          (
            ReservedPackage.Float64.value("float64_to_float32_bits"),
            (floatToBits32Fn, 1)
          ),
          (
            ReservedPackage.Float64.value("float64_to_Int"),
            (floatToIntFn, 1)
          ),
          (
            ReservedPackage.Float64.value("int_to_Float64"),
            (intToFloatFn, 1)
          )
        )

      val resultsByPackage: Map[
        PackageName,
        Map[Bindable, (List[ValueLike] => Env[ValueLike], Int)]
      ] =
        Map(
          predefPackage -> results,
          arrayPackage -> arrayResults,
          float64Package -> floatResults
        )

      def bosatsuListToPython(
          pyList: Code.Ident,
          bList: Expression
      ): Env[Statement] =
        Env.newAssignableVar
          .map { tmp =>
            // tmp = bList
            // while tmp != 0:
            //   //(_, h, tail) = tmp
            //   pyList.append(tmp[1])
            //   tmp = tmp[2]
            Code.block(
              tmp := bList,
              Code.While(
                isNonEmpty(tmp),
                Code.block(
                  Code.Call(pyList.dot(Code.Ident("append"))(headList(tmp))),
                  tmp := tailList(tmp)
                )
              )
            )
          }

      def unapply[A](
          expr: Expr[A]
      ): Option[(List[ValueLike] => Env[ValueLike], Int)] =
        expr match {
          case Global(_, p, name) =>
            resultsByPackage.get(p).flatMap(_.get(name))
          case _ => None
        }

      def makeLambda(
          arity: Int
      )(fn: List[ValueLike] => Env[ValueLike]): Env[ValueLike] =
        if (arity == 0) fn(Nil)
        else
          for {
            vars <- (1 to arity).toList.traverse(_ => Env.newAssignableVar)
            body <- fn(vars)
            res <- body match {
              case expr: Expression =>
                Env.pure(Code.Lambda(vars, expr))
              case _                =>
                val args = NonEmptyList.fromListUnsafe(vars)
                for {
                  defName <- Env.newHoistedDefName
                } yield Code
                  .block(Env.makeDef(defName, args, body))
                  .withValue(defName)
            }
          } yield res
    }

    class Ops[K](
        packName: PackageName,
        remap: (PackageName, Bindable) => Env[Option[ValueLike]],
        ns: CompilationNamespace[K],
        identityFn: Env[Expression]
    ) {
      private type InlineSlots = Option[Vector[Expression]]
      private val int64Package = ReservedPackage.Int64.name

      private def mathModule: Env[Code.Ident] =
        Env.importLiteral(NonEmptyList.one(Code.Ident("math")))

      private def progExtModule: Env[Code.Ident] =
        Env.importLiteral(NonEmptyList.one(Code.Ident("ProgExt")))

      // Prefer the package-level external remap so Jython tests and any
      // alternate Int64 runtime shims stay in sync with normal codegen.
      private def applyExternalFn(
          value: ValueLike,
          arg: Code.Expression
      ): Env[Code.Expression] =
        Env
          .onLastM(value)(fn => Env.pure[Code.ValueLike](fn(arg)))
          .map {
            case expr: Code.Expression => expr
            case other =>
              // $COVERAGE-OFF$
              throw new IllegalStateException(
                s"expected external application to stay expression-shaped, found: $other"
              )
            // $COVERAGE-ON$
          }

      private def boxInt64(expr: Code.Expression): Env[Code.Expression] =
        remap(
          int64Package,
          ReservedPackage.Int64.value("int_low_bits_to_Int64")
        ).flatMap {
          case Some(vl) =>
            applyExternalFn(vl, expr)
          case None =>
            progExtModule.map(_.dot(Code.Ident("_BosatsuInt64"))(expr))
        }

      private def unboxInt64(expr: Code.Expression): Env[Code.Expression] =
        remap(
          int64Package,
          ReservedPackage.Int64.value("int64_to_Int")
        ).flatMap {
          case Some(vl) =>
            applyExternalFn(vl, expr)
          case None =>
            progExtModule.map(_.dot(Code.Ident("int64_to_Int"))(expr))
        }

      // A long list literal is a cons tuple per item, nested as deep as the
      // list is long, which Python's parser rejects. Bind any item nested
      // Code.MaxNesting deep (the tail, for a list) to a temporary first.
      private def shallowTuple(items: List[Expression]): Env[ValueLike] =
        items
          .traverse { item =>
            if (
              Code.nestingDepth(item, Code.MaxNesting) + 1 >= Code.MaxNesting
            )
              Env.newAssignableVar.map(t => (Some(t := item), t))
            else Env.pure((None, item))
          }
          .map { pairs =>
            val tuple = Code.MakeTuple(pairs.map(_._2))
            pairs.flatMap(_._1) match {
              case Nil          => tuple
              case head :: tail => Code.block(head, tail*).withValue(tuple)
            }
          }

      /*
       * enums with no fields are integers
       * enums and structs are tuples
       * enums first parameter is their index
       * nats are just integers
       */
      def makeCons(ce: ConsExpr, args: List[ValueLike]): Env[ValueLike] = {
        // invariant: args.size == arity
        def applyAll(args: List[ValueLike]): Env[ValueLike] =
          ce match {
            case MakeEnum(variant, _, famArities) =>
              // if all arities are 0, we use
              // integers to represent,
              // otherwise, we use tuples with the first
              // item being the variant
              val useInts = famArities.forall(_ == 0)
              val vExpr = Code.fromInt(variant)
              if (useInts) Env.pure(vExpr)
              else {
                // we make a tuple with the variant in the first position
                Env.onLastsM(vExpr :: args)(shallowTuple)
              }
            case MakeStruct(arity) =>
              if (arity == 0) Env.pure(Code.Const.Unit)
              else Env.onLastsM(args)(shallowTuple)
            case ZeroNat =>
              Env.pure(Code.Const.Zero)
            case SuccNat =>
              Env.onLast(args.head)(_.evalPlus(Code.Const.One))
          }

        val sz = args.size
        def makeLam(cnt: Int, args: List[ValueLike]): Env[ValueLike] =
          if (cnt == 0) applyAll(args)
          else if (cnt < 0) {
            // too many args, this shouldn't typecheck
            // $COVERAGE-OFF$
            throw new IllegalStateException(s"invalid arity $sz for $ce")
            // $COVERAGE-ON$
          } else {
            // this is the case where we are using the constructor like a function
            assert(args.isEmpty)
            for {
              vs <- (1 to cnt).toList.traverse(_ => Env.newAssignableVar)
              body <- applyAll(vs)
              // TODO: if body isn't an expression, how can just adding a lambda
              // at the end be correct? the arguments will be below points that used it.
              // the onLast has to handle Code.Lambda specially
              res <- Env.onLast(body)(Code.Lambda(vs, _))
            } yield res
          }

        makeLam(ce.arity - sz, args)
      }

      private def cursorTest(
          test: StringTest[K],
          slotName: Option[Code.Ident],
          inlineSlots: InlineSlots,
          knownTrue: Boolean
      ): Env[ValueLike] =
        test.inputs.traverse(loop(_, slotName, inlineSlots)).flatMap { vs =>
          Env.onLastsM(vs) { xs =>
            val s = xs.head
            val i = xs(1)
            val zero = Code.fromInt(0)
            def width(lit: String) = Code.fromInt(lit.codePointCount(0, lit.length))
            def length = Code.Ident("len")(s)
            def hit(pos: Code.Expression) = !(pos :< zero)
            def save(
                cond: Code.Expression,
                writes: (Option[LocalAnonMut], Code.Expression)*
            ): Env[ValueLike] =
              writes.toList.collect { case (Some(m), x) => (m, x) }
                .traverse { case (m, x) => Env.nameForAnon(m.ident).map((_, x)) }
                .map {
                  case Nil => cond
                  case pairs =>
                    val effects = pairs match {
                      // Both right hand sides must see the old inputs.
                      case (a, x) :: (b, y) :: Nil if y.countOf(a) > 0 =>
                        Code.MakeTuple(List(a, b)) := Code.MakeTuple(List(x, y))
                      case _ => pairs.foldLeft[Code.Statement](Code.Pass) {
                        case (acc, (v, x)) => acc :+ (v := x)
                      }
                    }
                    val success = effects.withValue(Code.Const.True)
                    if (knownTrue) success
                    else Code.ValueLike.ifThenElse(cond, success, Code.Const.False)
                }
            test match {
              case StringFind(mode, _, _, limit, lit, at, end) =>
                val text = Code.PyString(lit)
                def anchor(method: String): Code.Expression = {
                  val check = s.dot(Code.Ident(method))
                  if (limit.nonEmpty) check(text, i, xs(2))
                  else if (i == zero) check(text)
                  else check(text, i)
                }
                mode match {
                  case StringFindMode.Prefix =>
                    save(anchor("startswith"), at -> i, end -> (i + width(lit)))
                  case StringFindMode.Suffix =>
                    val stop = limit.fold(length)(_ => xs(2))
                    save(anchor("endswith"), at -> (stop - width(lit)), end -> stop)
                  case StringFindMode.Anywhere
                      if limit.isEmpty && i == zero && at.isEmpty && end.isEmpty =>
                    Env.pure(Code.Op(text, Code.Const.In, s))
                  case StringFindMode.Anywhere =>
                    val find = s.dot(Code.Ident("find"))
                    val pos = if (limit.isEmpty) find(text, i) else find(text, i, xs(2))
                    if (at.isEmpty && end.isEmpty) Env.pure(hit(pos))
                    else Env.newAssignableVar.flatMap { p =>
                      save(hit(p), at -> p, end -> (p + width(lit))).map((p := pos).withValue(_))
                    }
                }
              case StringNext(mode, _, _, ch, end) =>
                val next = i + Code.fromInt(1)
                val ok = mode match {
                  case StringNextMode.Advance    => i :< length
                  case StringNextMode.RequireEnd => next =:= length
                }
                save(ok, ch -> Code.SelectItem(s, i), end -> next)
            }
          }
        }

      def boolExpr(
          ix: BoolExpr[K],
          slotName: Option[Code.Ident],
          inlineSlots: InlineSlots,
          knownTrue: Boolean
      ): Env[ValueLike] =
        def compareRelExpr(
            left: Code.Expression,
            rel: matchless.CompareRel,
            right: Code.Expression
        ): Code.Expression =
          rel match {
            case matchless.CompareRel.Eq  => left =:= right
            case matchless.CompareRel.Ne  => left =!= right
            case matchless.CompareRel.Lt  => left :< right
            case matchless.CompareRel.Lte => !(right :< left)
            case matchless.CompareRel.Gt  => left :> right
            case matchless.CompareRel.Gte => !(left :< right)
          }

        def compareCmpExpr(
            cmp: Code.Expression,
            rel: matchless.CompareRel
        ): Code.Expression =
          rel match {
            case matchless.CompareRel.Eq  => cmp =:= 1
            case matchless.CompareRel.Ne  => cmp =!= 1
            case matchless.CompareRel.Lt  => cmp =:= 0
            case matchless.CompareRel.Lte => cmp =!= 2
            case matchless.CompareRel.Gt  => cmp =:= 2
            case matchless.CompareRel.Gte => cmp =!= 0
          }

        def floatCmpExpr(
            left: Code.Expression,
            right: Code.Expression
        ): Env[Code.Expression] =
          mathModule.map { math =>
            val leftNaN = math.dot(Code.Ident("isnan"))(left)
            val rightNaN = math.dot(Code.Ident("isnan"))(right)
            val neitherNaN = Code
              .Ternary(
                0,
                left :< right,
                Code.Ternary(1, left =:= right, 2)
              )
              .simplify
            Code
              .Ternary(
                Code.Ternary(1, rightNaN, 0),
                leftNaN,
                Code.Ternary(2, rightNaN, neitherNaN)
              )
              .simplify
          }

        def compareFloatExpr(
            left: Code.Expression,
            rel: matchless.CompareRel,
            right: Code.Expression
        ): Env[Code.Expression] =
          floatCmpExpr(left, right).map(compareCmpExpr(_, rel))

        def compareStringExpr(
            left: Code.Expression,
            rel: matchless.CompareRel,
            right: Code.Expression
        ): Env[Code.Expression] =
          PredefExternal
            .cmpStringFn(left :: right :: Nil)
            .flatMap(Env.onLast(_)(compareCmpExpr(_, rel)))
            .map {
              case expr: Code.Expression => expr
              case other =>
                // $COVERAGE-OFF$
                throw new IllegalStateException(
                  s"expected string comparison to stay expression-shaped, found: $other"
                )
              // $COVERAGE-ON$
            }

        ix match {
          case t: StringTest[K] => cursorTest(t, slotName, inlineSlots, knownTrue)
          case Compare(domain, left, rel, right) =>
            (loop(left, slotName, inlineSlots), loop(right, slotName, inlineSlots))
              .flatMapN { (leftValue, rightValue) =>
                Env.onLastsM(leftValue :: rightValue :: Nil) {
                  case lhs :: rhs :: Nil =>
                    domain match {
                      case BuiltinCompareDomain.Int64Domain =>
                        (unboxInt64(lhs), unboxInt64(rhs)).mapN(compareRelExpr(_, rel, _))
                      case BuiltinCompareDomain.Float64Domain =>
                        compareFloatExpr(lhs, rel, rhs)
                      case BuiltinCompareDomain.StringDomain | BuiltinCompareDomain.CharDomain =>
                        (rel, right) match {
                          case (matchless.CompareRel.Eq | matchless.CompareRel.Ne, _) |
                              (_, Literal(Lit.Str(""))) =>
                            Env.pure(compareRelExpr(lhs, rel, rhs))
                          case _ => compareStringExpr(lhs, rel, rhs)
                        }
                      case BuiltinCompareDomain.IntDomain =>
                        Env.pure(compareRelExpr(lhs, rel, rhs))
                    }
                  case _ =>
                    throw new IllegalStateException("expected two comparison operands")
                }
              }
          case EqualsNat(nat, zeroOrSucc) =>
            val natF = loop(nat, slotName, inlineSlots)

            if (zeroOrSucc.isZero)
              natF.flatMap(Env.onLast(_)(_ =:= 0))
            else
              natF.flatMap(Env.onLast(_)(_ :> 0))

          case TrueConst     => Env.pure(Code.Const.True)
          case And(ix1, ix2) =>
            (
              boolExpr(ix1, slotName, inlineSlots, knownTrue),
              boolExpr(ix2, slotName, inlineSlots, knownTrue)
            )
              .flatMapN(Env.andCode(_, _))
          case CheckVariantSet(enumV, NonEmptyList(idx, Nil), _, famArities) =>
            // if all arities are 0, we use
            // integers to represent,
            // otherwise, we use tuples with the first
            // item being the variant
            val useInts = famArities.forall(_ == 0)
            loop(enumV, slotName, inlineSlots).flatMap { tup =>
              Env.onLast(tup) { t =>
                (if (useInts) {
                   // this is represented as an integer
                   t =:= idx
                 } else
                   t.get(0) =:= idx).simplify
              }
            }
          case CheckVariantSet(enumV, idxs, _, famArities) =>
            val useInts = famArities.forall(_ == 0)
            val inSet = InSetCompiler.compile(famArities.length, idxs)

            def renderMembership(
                variantExpr: Code.Expression,
                membership: InSetCompiler.BoolExpr
            ): Code.Expression =
              membership match {
                case InSetCompiler.BoolExpr.TrueConst =>
                  Code.Const.True
                case InSetCompiler.BoolExpr.FalseConst =>
                  Code.Const.False
                case InSetCompiler.BoolExpr.Compare(op, rhs) =>
                  val lit = Code.fromInt(rhs)
                  op match {
                    case InSetCompiler.CmpOp.Eq =>
                      variantExpr =:= lit
                    case InSetCompiler.CmpOp.Ne =>
                      variantExpr =!= lit
                    case InSetCompiler.CmpOp.Lt =>
                      variantExpr :< lit
                    case InSetCompiler.CmpOp.Ge =>
                      // Python codegen has no dedicated >= node; use not(<).
                      !(variantExpr :< lit)
                  }
                case InSetCompiler.BoolExpr.And(left, right) =>
                  renderMembership(variantExpr, left)
                    .eval(Code.Const.And, renderMembership(variantExpr, right))
                case InSetCompiler.BoolExpr.Or(left, right) =>
                  renderMembership(variantExpr, left)
                    .eval(Code.Const.Or, renderMembership(variantExpr, right))
                case InSetCompiler.BoolExpr.Not(value) =>
                  !renderMembership(variantExpr, value)
              }

            loop(enumV, slotName, inlineSlots).flatMap { tup =>
              Env.onLast(tup) { t =>
                val variantExpr =
                  if (useInts) t
                  else t.get(0)

                renderMembership(variantExpr, inSet).simplify
              }
            }
          case SetMut(LocalAnonMut(mut), expr) =>
            (Env.nameForAnon(mut), loop(expr, slotName, inlineSlots)).flatMapN {
              (ident, result) =>
                Env.onLast(result) { resx =>
                  (ident := resx).withValue(Code.Const.True)
                }
            }
          case LetBool(n @ Left(LocalAnon(_)), v, in)
              if !matchless.BoolExpr.usesBinding(in, n) =>
            (
              loop(v, slotName, inlineSlots),
              boolExpr(in, slotName, inlineSlots, knownTrue)
            ).mapN { (value, result) =>
              Code.always(value).withValue(result)
            }
          case LetBool(n, v, in) =>
            doLet(
              n,
              v,
              boolExpr(in, slotName, inlineSlots, knownTrue),
              slotName,
              inlineSlots
            )
          case LetMutBool(_, in) =>
            // in python we just ignore this
            boolExpr(in, slotName, inlineSlots, knownTrue)
        }

      private def capturedLambdaValue(
          expr: Lambda[K],
          slotName: Option[Code.Ident],
          inlineSlots: InlineSlots
      ): Env[ValueLike] = {
        val Lambda(captures, _, _, _) = expr
        assert(captures.nonEmpty)

        for {
          factoryName <- Env.newHoistedDefName
          captureParams <- captures.traverse(_ => Env.newAssignableVar)
          capturedValue <- loop(
            expr.copy(captures = Nil),
            None,
            Some(captureParams.map[Expression](identity).toVector)
          )
          captureVals <- captures.traverse(loop(_, slotName, inlineSlots))
          value <- Env.onLasts(captureVals) { args =>
            Code
              .block(
                Env.makeDef(
                  factoryName,
                  NonEmptyList.fromListUnsafe(captureParams),
                  capturedValue
                )
              )
              .withValue(Code.Apply(factoryName, args))
          }
        } yield value
      }

      // if expr is a Lambda handle it
      def topFn(
          name: Code.Ident,
          expr: Lambda[K],
          slotName: Option[Code.Ident],
          inlineSlots: InlineSlots
      ): Env[Statement] =
        expr match {
          case fn if isIdentity(fn) =>
            identityFn.map(name := _)
          case Lambda(Nil, recName, args, body) =>
            recName.traverse_(Env.bindTo(_, name)) *> args
              .traverse(Env.bind(_))
              .flatMap { as =>
                loop(body, None, inlineSlots)
                  .map(Env.makeDef(name, as, _))
              } <* args.traverse_(Env.unbind(_)) <* recName.traverse_(
              Env.unbind(_)
            )
          case lam =>
            capturedLambdaValue(lam, slotName, inlineSlots)
              .flatMap(Env.onLast(_)(value => (name := value).withValue(Code.Const.Unit)))
              .map(Code.always)
        }

      def doLet(
          name: Either[LocalAnon, Bindable],
          value: Expr[K],
          inF: Env[ValueLike],
          slotName: Option[Code.Ident],
          inlineSlots: InlineSlots
      ): Env[ValueLike] =
        name match {
          case Right(b) =>
            // value b is in scope after ve
            for {
              ve <- loop(value, slotName, inlineSlots)
              bi <- Env.bind(b)
              ine <- inF
              _ <- Env.unbind(b)
            } yield ((bi := ve).withValue(ine))
          case Left(LocalAnon(l)) =>
            // anonymous names never shadow
            (Env.nameForAnon(l), loop(value, slotName, inlineSlots))
              .flatMapN { (bi, vE) =>
                inF.map((bi := vE).withValue(_))
              }
        }
      private def applyExpr(
          fn: Expr[K],
          args: NonEmptyList[Env[ValueLike]],
          slotName: Option[Code.Ident],
          inlineSlots: InlineSlots
      ): Env[ValueLike] =
        fn match {
          case PredefExternal((external, _)) =>
            args.toList.sequence.flatMap(external)
          case cons: ConsExpr =>
            args.sequence.flatMap(values => makeCons(cons, values.toList))
          case _ =>
            (loop(fn, slotName, inlineSlots), args.sequence).flatMapN {
              (fnValue, argValues) =>
                Env.onLasts(fnValue :: argValues.toList) {
                  case callee :: arguments => Code.Apply(callee, arguments)
                  case Nil =>
                    // $COVERAGE-OFF$
                    sys.error("expected a function and its arguments")
                    // $COVERAGE-ON$
                }
            }
        }

      def loop(
          expr: Expr[K],
          slotName: Option[Code.Ident],
          inlineSlots: InlineSlots
      ): Env[ValueLike] =
        expr match {
          case fn: Lambda[K] if isIdentity(fn) =>
            identityFn
          case Lambda(Nil, recName, args, res) =>
            val defName = recName match {
              case None    => Env.newAssignableVar
              case Some(n) => Env.bind(n)
            }
            def buildLambdaValue(
                args: NonEmptyList[Code.Ident],
                defName: Code.Ident,
                prefix: Option[Statement],
                body: ValueLike
            ): Env[ValueLike] =
              (prefix, body, recName) match {
                case (None, x: Expression, None) =>
                  Env.pure(Code.Lambda(args.toList, x))
                case _ =>
                  for {
                    _ <- recName.fold(Monad[Env].unit)(Env.unbind(_))
                    defn = Env.makeDef(defName, args, body)
                    block = Code.blockFromList(prefix.toList ::: defn :: Nil)
                  } yield block.withValue(defName)
              }

            (
              args.traverse(Env.bind(_)),
              defName,
              loop(res, None, inlineSlots)
            )
              .flatMapN { case (args, defName, body) =>
                buildLambdaValue(args, defName, None, body)
              } <* args.traverse_(Env.unbind(_))
          case lam: Lambda[K] =>
            // Python closures capture locals by reference. When lambdas are
            // allocated inside lowered loops, that late binding corrupts
            // Bosatsu's by-value capture semantics. Route captured lambdas
            // through a tiny factory scope so each allocation freezes its
            // current capture values.
            capturedLambdaValue(lam, slotName, inlineSlots)

          case WhileExpr(cond, effect, res) =>
            (
              boolExpr(cond, slotName, inlineSlots, knownTrue = false),
              loop(effect, slotName, inlineSlots),
              loop(res, slotName, inlineSlots),
              Env.newAssignableVar
            )
              .mapN { (cond, effect, res, c) =>
                Code
                  .block(
                    c := cond,
                    Code.While(
                      c,
                      Code.block(
                        Code.always(effect),
                        c := cond
                      )
                    )
                  )
                  .withValue(res)
              }
          case PredefExternal((fn, arity)) =>
            // make a lambda
            PredefExternal.makeLambda(arity)(fn)
          case Global(k, p, n) =>
            remap(p, n)
              .flatMap {
                case Some(v) => Env.pure(v)
                case None    =>
                  if (p == packName) {
                    // This is just a name in the local package
                    Env.topLevelName(n)
                  } else {
                    val ident = ns.globalIdent(k, p)
                    (Env.importPackage(ident), Env.topLevelName(n))
                      .mapN(Code.DotSelect(_, _))
                  }
              }
          case Local(b)         => Env.deref(b)
          case LocalAnon(a)     => Env.nameForAnon(a)
          case LocalAnonMut(m)  => Env.nameForAnon(m)
          case ClosureSlot(idx) =>
            inlineSlots match {
              case Some(inlined) =>
                inlined.lift(idx) match {
                  case Some(e) => Env.pure(e)
                  case None    =>
                    // $COVERAGE-OFF$
                    throw new IllegalStateException(
                      s"saw $expr when inlined slots size ${inlined.size}"
                    )
                  // $COVERAGE-ON$
                }
              case None =>
                slotName match {
                  case Some(ident) => Env.pure(ident.get(idx))
                  case None        =>
                    // $COVERAGE-OFF$
                    // this should be impossible for well formed Matchless AST
                    throw new IllegalStateException(
                      s"saw $expr when there is no defined slot"
                    )
                  // $COVERAGE-ON$
                }
            }
          case v: StringSlice[K] =>
            v.inputs.traverse(loop(_, slotName, inlineSlots)).flatMap { vs =>
              Env.onLasts(vs) { xs =>
                Code.SelectRange(xs.head, Option.when(xs(1) != Code.fromInt(0))(xs(1)), v.end.map(_ => xs(2)))
              }
            }
          case app @ App(fn, args) =>
            def lower(arg: Expr[K]): Env[ValueLike] =
              loop(arg, slotName, inlineSlots)

            flattenApp2(app) match {
              case Some((steps, last)) =>
                val steps1 = steps.map { case (callee, arg) => (callee, lower(arg)) }
                steps1.toList.foldRight(lower(last)) { case ((callee, arg), tail) =>
                  applyExpr(callee, NonEmptyList.of(arg, tail), slotName, inlineSlots)
                }
              case None =>
                applyExpr(fn, args.map(lower), slotName, inlineSlots)
            }
          case Let(Right(b), fn: Lambda[K], in) if fn.captures.isEmpty =>
            for {
              hoistedName <- Env.newHoistedDefName
              defStmt <- topFn(hoistedName, fn, None, None)
              _ <- Env.lift(defStmt)
              _ <- Env.bindTo(b, hoistedName)
              ine <- loop(in, slotName, inlineSlots)
              _ <- Env.unbind(b)
            } yield ine
          case Let(Left(LocalAnon(l)), fn: Lambda[K], in) =>
            // Anonymous names never shadow.
            for {
              bi <- Env.nameForAnon(l)
              stmt <- topFn(bi, fn, slotName, inlineSlots)
              ine <- loop(in, slotName, inlineSlots)
            } yield stmt.withValue(ine)
          case Let(localOrBind @ Left(LocalAnon(_)), notFn, in)
              if !Expr.usesBinding(in, localOrBind) =>
            (
              loop(notFn, slotName, inlineSlots),
              loop(in, slotName, inlineSlots)
            ).mapN { (value, result) =>
              Code.always(value).withValue(result)
            }
          case Let(localOrBind, value, in) =>
            // A captured lambda also needs the ordinary let order. Its
            // captures read the enclosing bindings before this name exists.
            doLet(
              localOrBind,
              value,
              loop(in, slotName, inlineSlots),
              slotName,
              inlineSlots
            )
          case LetMut(LocalAnonMut(_), in) =>
            // we could delete this name, but
            // there is no need to
            loop(in, slotName, inlineSlots)
          case Literal(lit)         => Env.pure(Code.litToExpr(lit))
          case CursorZero          => Env.pure(Code.fromInt(0))
          case LitInt64(value)      =>
            boxInt64(Code.PyInt(java.math.BigInteger.valueOf(value)))
          case ifExpr @ If(_, _, _) =>
            val (ifs, last) = ifExpr.flatten

            val ifsV = ifs.traverse { case (c, t) =>
              (
                boolExpr(c, slotName, inlineSlots, knownTrue = false),
                loop(t, slotName, inlineSlots)
              ).tupled
            }

            (ifsV, loop(last, slotName, inlineSlots)).mapN { (ifs, elseV) =>
              Env.ifElse(ifs, elseV)
            }.flatten
          case switch @ SwitchVariant(_, _, _, _) =>
            val order = Order.fromOrdering(using ns.keyOrder)
            loop(switch.toIfElse(using order), slotName, inlineSlots)

          case Always.SetChain(setmuts, result) =>
            (
              setmuts.traverse { case (LocalAnonMut(mut), v) =>
                Env.nameForAnon(mut).product(loop(v, slotName, inlineSlots))
              },
              loop(result, slotName, inlineSlots)
            ).mapN { (assigns, result) =>
              Code
                .blockFromList(
                  assigns.toList.map { case (mut, v) =>
                    mut := v
                  }
                )
                .withValue(result)
            }
          case Always(cond, expr) =>
            (
              boolExpr(cond, slotName, inlineSlots, knownTrue = true).map(Code.always),
              loop(expr, slotName, inlineSlots)
            )
              .mapN(_.withValue(_))

          case GetEnumElement(expr, _, idx, _, _) =>
            // nonempty enums are just structs with the first element being the variant
            // we could assert the v matches when debugging, but typechecking
            // should assure this
            loop(expr, slotName, inlineSlots).flatMap { tup =>
              Env.onLast(tup)(_.get(idx + 1))
            }
          case GetStructElement(expr, idx, _) =>
            loop(expr, slotName, inlineSlots).flatMap { tup =>
              Env.onLast(tup)(_.get(idx))
            }
          case PrevNat(expr) =>
            // Nats are just integers
            loop(expr, slotName, inlineSlots).flatMap { nat =>
              Env.onLast(nat)(_.evalMinus(Code.Const.One))
            }
          case cons: ConsExpr => makeCons(cons, Nil)
        }
    }
  }
}
