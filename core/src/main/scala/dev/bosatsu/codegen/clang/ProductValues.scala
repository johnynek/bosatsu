package dev.bosatsu.codegen.clang

import dev.bosatsu.matchless.SplitProducts

/** The C calling convention for a direct, projection-only result. Only the
  * outer product is unboxed. Its fields are ordinary runtime values.
  */
private[clang] object ProductValues {
  import Code.*

  val getField: Ident = RuntimeIdent("get_struct_index")
  def allocator(size: Int): Ident = Ident(s"alloc_struct$size")
  def field(i: Int): Ident = Ident(s"f$i")

  final case class Layout(size: Int) {
    val tpe = TypeIdent.StructType(s"bsts_c_product$size")
    def definition: Statement =
      DefineComplex(tpe, List.tabulate(size)(i => (TypeIdent.BValue, field(i))))
  }

  final case class Worker[A](fn: Ident, result: SplitProducts.Result[A]) {
    val name = Ident(s"bsts_c_fields_${fn.name}")
    val layout = Layout(result.fields.length)

    def wrapper(params: List[Param]): DeclareFn = {
      val value = Ident("bsts_c_result")
      val fields = List.tabulate(layout.size)(i => value.select(field(i)))
      val body = block(
        DeclareVar(Nil, layout.tpe, value, Some(name(params.map(_.name)*))),
        allocator(layout.size)(fields*).ret
      )
      DeclareFn(Attr.Static :: Nil, TypeIdent.BValue, fn, params, Some(body))
    }
  }
}
