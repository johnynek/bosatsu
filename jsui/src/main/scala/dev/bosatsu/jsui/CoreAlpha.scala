package dev.bosatsu.jsui

import _root_.bosatsu.{TypedAst => proto}
import dev.bosatsu.{Package, PackageMap, PackageName, Parser, ProtoConverter}
import dev.bosatsu.graph.Dag
import java.util.Base64
import scala.collection.immutable.SortedSet

private[jsui] object CoreAlpha {
  val exported: SortedSet[PackageName] =
    SortedSet.from(
      CoreAlphaData.exported.map(Parser.unsafeParse(PackageName.parser, _))
    )

  // Decode once, on the first import. A project using just Predef never
  // has to load the rest of the library.
  private lazy val packages: PackageMap.Compiled = {
    val bytes = Base64.getDecoder.decode(CoreAlphaData.chunks.mkString)
    val bundle = proto.Packages.parseFrom(bytes)
    val (_, compiled) =
      ProtoConverter.packagesFromProtoBundles(List(bundle), Nil).get
    PackageMap.fromIterable(compiled)
  }

  /** Only include the packages this project needs. In particular a tab can
    * supply its own package even if the library exports the same name. Leave
    * malformed headers to the compiler for its usual diagnostics.
    */
  def dependencies(sources: List[String]): List[Package.Compiled] = {
    val headers =
      sources.flatMap(Package.headerParser.parse(_).toOption.map(_._2))
    val local = SortedSet.from(headers.map(_._1))
    val roots = headers.flatMap(_._2.map(_.pack)).filter(exported -- local)
    val needed = Dag.transitiveSet(roots) { name =>
      packages.toMap(name).allImportPacks.filterNot(_.isPredef)
    }
    needed.toList.map(name => packages.toMap(name))
  }
}
