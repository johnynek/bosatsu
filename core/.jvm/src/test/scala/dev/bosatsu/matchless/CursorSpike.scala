package dev.bosatsu.matchless

import dev.bosatsu.IorMethods.*
import cats.Eval
import cats.data.NonEmptyList
import dev.bosatsu.{CompileOptions, Identifier, LocationMap, Package, PackageMap, Par, Parser, Predef, Value}
import dev.bosatsu.codegen.CompilationSource
import dev.bosatsu.codegen.clang.{ClangGen, Code}
import dev.bosatsu.codegen.python.PythonGen
import java.nio.file.{Files, Paths}

/** JVM driver for scripts/cursor_spike.py. All fixtures go through the compiler. */
object CursorSpike {
  private val source = """package CursorProbe
export (prefix, suffix, contains, split, segment, overlap, listsegment, between, unicode, headtail, one, main)

def prefix(s: String) -> Bool: s matches "http://${_}"
def suffix(s: String) -> Bool: s matches "${_}!"
def contains(s: String) -> Bool: s matches "${_}foo${_}"
def split(s: String) -> (String, String):
  match s:
    case "${k}=${v}": (k, v)
    case _: ("", "")
def segment(s: String) -> Bool: s matches "p${_}a${_}b"
def overlap(s: String) -> Bool: s matches "${_}aa${rest}" if rest matches ""
def listsegment(s: List[Char]) -> Bool: s matches [.'p', *_, .'a', *_, .'b']
def between(s: String) -> String:
  match s:
    case "p${_}aa${mid}ab": mid
    case _: "#"
def unicode(s: String) -> Bool: s matches "${_}👋👋${rest}" if rest matches "!"
def headtail(s: String) -> (Char, String):
  match s:
    case "$.{c}${rest}": (c, rest)
    case _: (.'?', "")
def one(s: String) -> Bool:
  match s:
    case "$.{c}": c matches .'👋'
    case _: False
main = (prefix, suffix, contains, split, segment, overlap, listsegment, between, unicode, headtail, one)
"""

  def main(args: Array[String]): Unit = Par.noParallelism {
    val dir = Files.createDirectories(Paths.get(args(0)))
    def write(name: String, text: String): Unit = {
      val _ = Files.writeString(dir.resolve(name), text)
    }
    def generate(stem: String, program: String) = {
      write(s"$stem.bosatsu", program)
      val pack = Parser.unsafeParse(Package.parser, program)
      val pm = PackageMap.typeCheckParsed(
        NonEmptyList.one((("cursor", LocationMap(program)), pack)),
        Nil, "<predef>", CompileOptions.Default
      ).strictToValidated.fold(errs => sys.error(errs.toList.mkString("\n")), identity)
      val ns = CompilationSource.namespace(pm)
      val c = ClangGen(pm).renderMain(pack.name, Identifier.Name("main"), Code.Ident("run_main"))
        .fold(err => sys.error(err.toString), _.render(120))
      write(s"$stem.c", c)
      val modules = PythonGen.renderAll(ns, Map.empty, Map.empty)(using summon[Par.EC])(())
      write(s"$stem.py", modules(pack.name)._2.render(120))
      if (stem == "laws") {
        // Captured list prefixes use the generated Predef.reverse.
        val _ = Files.createDirectories(dir.resolve("Bosatsu"))
        write("Bosatsu/Predef.py", modules(dev.bosatsu.PackageName.PredefName)._2.render(120))
      }
      ns.compiled(())(pack.name)
    }
    val _ = generate("laws", SequencePatternLaws.replaySource)
    val compiled = generate("probe", source)
    val codec = MatchlessEdn.exprCodec[Unit]
    write("probe.edn", compiled.map { case (n, e) =>
      val rendered = codec.render(e)
      require(codec.parse(rendered) == Right(e), n.sourceCodeRepr)
      val nodes = ExprTraversal.foldNodes(e, 0)((size, _) => size + 1)
      println(s"Nodes ${n.sourceCodeRepr} $nodes")
      n.sourceCodeRepr + "\n" + rendered
    }.mkString("\n"))
    val byName = compiled.toMap
    def get(name: String): NonEmptyList[Value] => Value =
      ToValue.traverse(List(byName(Identifier.Name(name)))) { (_, p, n) =>
        n match {
          case b: Identifier.Bindable =>
            Eval.now(Predef.pureExternals.toMap((p, b)).call(dev.bosatsu.rankn.Type.IntType))
          case _ => sys.error(n.toString)
        }
      }.head.value.asFn
    val cases = List("prefix", "suffix", "contains", "segment", "overlap").map(n => n -> get(n))
    val split = get("split")
    val listSegment = get("listsegment")
    val between = get("between")
    val unicode = get("unicode")
    val headtail = get("headtail")
    val one = get("one")
    val samples = List("", "👋", "👋x", "\u0000", "€x", "áa", "http://x", "no!", "foo", "aaa", "aaaX", "👋aaa", "pab", "paab!", "p👋a\u0000b", "👋=a=b", "=z", "a=", "p" + ("a" * 64),
      "👋👋👋!", "👋👋?!", "paab", "paaab", "paaaaab", "pxaaa👋ab", "p😀aa\u0000ab")
    samples.foreach { s =>
      val in = NonEmptyList.one(Value.Str(s))
      val width = if (s.isEmpty) 0 else Character.charCount(s.codePointAt(0))
      val head = if (s.isEmpty) "?" else s.take(width)
      require(headtail(in) == Value.Tuple(Value.Str(head), Value.Str(s.drop(width))), s)
      require((one(in).asSum.variant == 1) == (s == "👋"), s)
      val seg = s.startsWith("p") && s.endsWith("b") && s.contains("a")
      cases.foreach { case (n, fn) =>
        val want = n match {
          case "prefix" => s.startsWith("http://")
          case "suffix" => s.endsWith("!")
          case "contains" => s.contains("foo")
          case "segment" => seg
          case "overlap" => s.endsWith("aa")
          case _ => sys.error(n)
        }
        require((fn(in).asSum.variant == 1) == want, s"$n on $s")
      }
      val first = s.indexOf("aa", 1)
      val middle = if (s.startsWith("p") && s.endsWith("ab") && first >= 0 && first + 2 <= s.length - 2)
        s.substring(first + 2, s.length - 2) else "#"
      require(between(in) == Value.Str(middle), s)
      require((unicode(in).asSum.variant == 1) == s.endsWith("👋👋!"), s)
      val i = s.indexOf('=')
      val pair = if (i < 0) ("", "") else (s.take(i), s.drop(i + 1))
      require(split(in) == Value.Tuple(Value.Str(pair._1), Value.Str(pair._2)), s)
      val chars = s.codePoints().toArray.toList.map(c => Value.Str(new String(Character.toChars(c))))
      require((listSegment(NonEmptyList.one(Value.VList(chars))).asSum.variant == 1) == seg, s)
    }
    println(s"Value: ${samples.size * 11} checks passed")
    val benches = cases.filterNot(_._1 == "overlap") ++
      List("segment_hit" -> get("segment"), "listsegment" -> listSegment, "split" -> split, "headtail" -> headtail, "one" -> one, "one_miss" -> one)
    for ((n, fn) <- benches; size <- n match {
      case "segment" => List(64, 128, 256)
      case "one" => List(1)
      case "one_miss" => List(2)
      case _ => List(256)
    }) {
      val text = "p" + ("a" * size)
      val arg = n match {
        case "listsegment" => Value.VList((text + "b").toList.map(c => Value.Str(c.toString)))
        case "segment_hit" => Value.Str(text + "b")
        case "one" => Value.Str("👋")
        case "one_miss" => Value.Str("👋a")
        case "headtail" => Value.Str("👋" + text)
        case "split" => Value.Str(text.updated(size / 2, '='))
        case _ => Value.Str(text)
      }
      val in = NonEmptyList.one(arg)
      val reps = if (n == "listsegment" || (n == "segment" && !StringMatcher.cursorSpike)) 500 else 30000
      def measure(): Long = {
        var i = 0
        var hits = 0
        val start = System.nanoTime()
        while (i < reps) {
          val out = fn(in)
          hits += (if (n == "split" || n == "headtail") out.asProduct.values.length else out.asSum.variant)
          i += 1
        }
        val expected = n match {
          case "segment_hit" | "listsegment" | "one" => reps
          case "split" | "headtail" => 2 * reps
          case _ => 0
        }
        require(hits == expected)
        (System.nanoTime() - start) / reps
      }
      val median = List.fill(7)(measure()).drop(2).sorted.apply(2)
      println(s"Value $n $size $median ns/op")
    }
  }
}
