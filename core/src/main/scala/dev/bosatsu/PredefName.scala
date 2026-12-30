package dev.bosatsu

import dev.bosatsu.Identifier.{Bindable, Constructor, Name}

/** Predef names that the compiler spells out, checked against the Predef
  * source when the compiler is compiled: a misspelled name fails to compile
  * rather than failing when a program reaches it. Each argument must be a
  * string literal. See [[CheckedNames]].
  */
object PredefName {

  /** The Predef source, which [[Predef.predefString]] embeds */
  inline val source = CheckedNames.predefSource

  /** A value in Predef's export list */
  inline def value(inline name: String): Name =
    Name(CheckedNames.exportedValue(name))

  /** A constructor of a type that Predef exports with its constructors */
  inline def constructor(inline name: String): Constructor =
    Constructor(CheckedNames.constructor(name))

  /** A type in Predef's export list */
  inline def typeName(inline name: String): TypeName =
    TypeName(Constructor(CheckedNames.exportedType(name)))

  /** An external that Predef declares, as the key [[Externals]] registers its
    * implementation under
    */
  inline def external(inline name: String): (PackageName, Bindable) =
    (PackageName.PredefName, Name(CheckedNames.external(name)))
}

/** The Predef names that the compiler spells out in more than one place */
object PredefNames {
  val True: Constructor = PredefName.constructor("True")
  val False: Constructor = PredefName.constructor("False")
  val EmptyList: Constructor = PredefName.constructor("EmptyList")
  val NonEmptyList: Constructor = PredefName.constructor("NonEmptyList")
  val Unit: Constructor = PredefName.constructor("Unit")
  val Some: Constructor = PredefName.constructor("Some")
  val LT: Constructor = PredefName.constructor("LT")
  val EQ: Constructor = PredefName.constructor("EQ")
  val GT: Constructor = PredefName.constructor("GT")

  val add: Name = PredefName.value("add")
  val sub: Name = PredefName.value("sub")
  val mul: Name = PredefName.value("mul")
  val div: Name = PredefName.value("div")
  val shift_right_Int: Name = PredefName.value("shift_right_Int")
  val cmp_Int: Name = PredefName.value("cmp_Int")
  val cmp_Float64: Name = PredefName.value("cmp_Float64")
  val cmp_String: Name = PredefName.value("cmp_String")
  val cmp_Char: Name = PredefName.value("cmp_Char")
  val eq_Int: Name = PredefName.value("eq_Int")
  val eq_Float64: Name = PredefName.value("eq_Float64")
  val eq_Char: Name = PredefName.value("eq_Char")
  val partition_String: Name = PredefName.value("partition_String")
  val rpartition_String: Name = PredefName.value("rpartition_String")
  val uncons_String: Name = PredefName.value("uncons_String")
  val tail_or_empty_String: Name = PredefName.value("tail_or_empty_String")
  val char_to_String: Name = PredefName.value("char_to_String")
  val concat_List: Name = PredefName.value("concat_List")
  val reverse_List: Name = PredefName.value("reverse_List")
  val concat_all_String: Name = PredefName.value("concat_all_String")
}
