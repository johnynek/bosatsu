package dev.bosatsu

import cats.data.NonEmptyList
import dev.bosatsu.ReservedPackage.{
  Array as ArrayPackage,
  Eval as EvalPackage,
  Float64 as Float64Package,
  Int64 as Int64Package,
  Bytes as BytesPackage,
  IoRandom as IoRandomPackage,
  Lazy as LazyPackage,
  Prog as ProgPackage,
  ProtoWire as ProtoWirePackage,
  ProgConcurrent as ProgConcurrentPackage
}
import java.io.{
  BufferedOutputStream,
  ByteArrayInputStream,
  ByteArrayOutputStream,
  EOFException,
  IOException,
  InputStream,
  OutputStream,
  PushbackInputStream
}
import java.lang.ProcessBuilder.Redirect
import java.lang.Process as JProcess
import java.math.BigInteger
import java.nio.{ByteBuffer, CharBuffer}
import java.nio.channels.{Channels, FileChannel, SeekableByteChannel}
import java.nio.charset.{CharacterCodingException, StandardCharsets}
import java.nio.file.attribute.{
  BasicFileAttributes, BasicFileAttributeView, FileAttribute, PosixFileAttributeView, PosixFilePermissions,
  FileTime,
  PosixFileAttributes,
  PosixFilePermission
}
import java.nio.file.{
  AccessDeniedException,
  DirectoryNotEmptyException, DirectoryStream, SecureDirectoryStream, StandardCopyOption,
  FileAlreadyExistsException,
  Files,
  InvalidPathException,
  LinkOption,
  NoSuchFileException,
  NotDirectoryException,
  OpenOption,
  Path => JPath,
  StandardOpenOption
}
import java.time.Instant
import java.util.{EnumSet, Locale}
import java.util.concurrent.{ExecutionException, FutureTask, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}
import scala.util.control.NonFatal
import scala.util.DynamicVariable
object Predef {

  /** Loads a file *at compile time* as a means of embedding external files into
    * strings. This lets us avoid resources which compilicate matters for
    * scalajs.
    */
  private[bosatsu] inline def loadFileInCompile(file: String): String =
    ${ Macro.loadFileInCompileImpl('file) }

  /** String representation of the predef.
    */
  val predefString: String =
    loadFileInCompile(PredefName.source)

  private def addBytesExternals(externals: Externals): Externals =
    externals
      .add(
        BytesPackage.external("empty_Bytes"),
        FfiCall.Const(PredefImpl.emptyBytes)
      )
      .add(
        BytesPackage.external("int_List_to_Bytes"),
        FfiCall.Fn1(PredefImpl.int_List_to_Bytes(_))
      )
      .add(
        BytesPackage.external("int_Array_to_Bytes"),
        FfiCall.Fn1(PredefImpl.int_Array_to_Bytes(_))
      )
      .add(
        BytesPackage.external("bytes_to_Int_List"),
        FfiCall.Fn1(PredefImpl.bytes_to_Int_List(_))
      )
      .add(
        BytesPackage.external("bytes_to_Int_Array"),
        FfiCall.Fn1(PredefImpl.bytes_to_Int_Array(_))
      )
      .add(
        BytesPackage.external("cmp_Bytes"),
        FfiCall.Fn2(PredefImpl.cmp_Bytes(_, _))
      )
      .add(
        BytesPackage.external("tabulate_Bytes"),
        FfiCall.Fn2(PredefImpl.tabulate_Bytes(_, _))
      )
      .add(
        BytesPackage.external("length_Bytes"),
        FfiCall.Fn1(PredefImpl.length_Bytes(_))
      )
      .add(
        BytesPackage.external("bytes_to_hex_String"),
        FfiCall.Fn1(PredefImpl.bytes_to_hex_String(_))
      )
      .add(
        BytesPackage.external("get_map_Bytes"),
        FfiCall.Fn4(PredefImpl.get_map_Bytes(_, _, _, _))
      )
      .add(
        BytesPackage.external("get_or_Bytes"),
        FfiCall.Fn3(PredefImpl.get_or_Bytes(_, _, _))
      )
      .add(
        BytesPackage.external("get_le32_or_Bytes"),
        FfiCall.Fn3(PredefImpl.get_le32_or_Bytes(_, _, _))
      )
      .add(
        BytesPackage.external("get_be32_or_Bytes"),
        FfiCall.Fn3(PredefImpl.get_be32_or_Bytes(_, _, _))
      )
      .add(
        BytesPackage.external("get_le64_map_Bytes"),
        FfiCall.Fn4(PredefImpl.get_le64_map_Bytes(_, _, _, _))
      )
      .add(
        BytesPackage.external("get_be64_map_Bytes"),
        FfiCall.Fn4(PredefImpl.get_be64_map_Bytes(_, _, _, _))
      )
      .add(
        BytesPackage.external("foldl_Bytes"),
        FfiCall.Fn3(PredefImpl.foldl_Bytes(_, _, _))
      )
      .add(
        BytesPackage.external("foldr_Bytes"),
        FfiCall.Fn3(PredefImpl.foldr_Bytes(_, _, _))
      )
      .add(
        BytesPackage.external("concat_all_Bytes"),
        FfiCall.Fn1(PredefImpl.concat_all_Bytes(_))
      )
      .add(
        BytesPackage.external("slice_Bytes"),
        FfiCall.Fn3(PredefImpl.slice_Bytes(_, _, _))
      )
      .add(
        BytesPackage.external("starts_with_Bytes"),
        FfiCall.Fn2(PredefImpl.starts_with_Bytes(_, _))
      )
      .add(
        BytesPackage.external("ends_with_Bytes"),
        FfiCall.Fn2(PredefImpl.ends_with_Bytes(_, _))
      )
      .add(
        BytesPackage.external("index_of_Bytes"),
        FfiCall.Fn3(PredefImpl.index_of_Bytes(_, _, _))
      )
      .add(
        BytesPackage.external("string_to_utf8_Bytes"),
        FfiCall.Fn1(PredefImpl.string_to_utf8_Bytes(_))
      )
      .add(
        BytesPackage.external("utf8_Bytes_to_String"),
        FfiCall.Fn1(PredefImpl.utf8_Bytes_to_String(_))
      )
      .add(
        BytesPackage.external("utf8_Char_at"),
        FfiCall.Fn2(PredefImpl.utf8_Char_at(_, _))
      )

  private def addIoCoreExternals(externals: Externals): Externals =
    PredefIoCorePlatform.addIoCoreExternals(externals).add(
      IoRandomPackage.external("random_bytes"),
      FfiCall.Fn1(PredefImpl.prog_random_bytes(_))
    )

  // Shared with file-only evaluators. Keep host effects in evalExternals.
  private[bosatsu] val pureExternals: Externals =
    addBytesExternals(
      Externals.empty
      .add(PredefName.external("add"), FfiCall.Fn2(PredefImpl.add(_, _)))
      .add(PredefName.external("addf"), FfiCall.Fn2(PredefImpl.addf(_, _)))
      .add(PredefName.external("div"), FfiCall.Fn2(PredefImpl.div(_, _)))
      .add(
        PredefName.external("div_mod"),
        FfiCall.Fn2(PredefImpl.div_mod(_, _))
      )
      .add(PredefName.external("divf"), FfiCall.Fn2(PredefImpl.divf(_, _)))
      .add(PredefName.external("sub"), FfiCall.Fn2(PredefImpl.sub(_, _)))
      .add(PredefName.external("subf"), FfiCall.Fn2(PredefImpl.subf(_, _)))
      .add(PredefName.external("mul"), FfiCall.Fn2(PredefImpl.mul(_, _)))
      .add(PredefName.external("mulf"), FfiCall.Fn2(PredefImpl.mulf(_, _)))
      .add(PredefName.external("eq_Int"), FfiCall.Fn2(PredefImpl.eq_Int(_, _)))
      .add(
        PredefName.external("cmp_Int"),
        FfiCall.Fn2(PredefImpl.cmp_Int(_, _))
      )
      .add(
        PredefName.external("cmp_Float64"),
        FfiCall.Fn2(PredefImpl.cmp_Float64(_, _))
      )
      .add(
        PredefName.external("eq_Float64"),
        FfiCall.Fn2(PredefImpl.eq_Float64(_, _))
      )
      .add(
        PredefName.external("gcd_Int"),
        FfiCall.Fn2(PredefImpl.gcd_Int(_, _))
      )
      .add(
        PredefName.external("mod_Int"),
        FfiCall.Fn2(PredefImpl.mod_Int(_, _))
      )
      .add(
        PredefName.external("shift_right_Int"),
        FfiCall.Fn2(PredefImpl.shift_right_Int(_, _))
      )
      .add(
        PredefName.external("shift_left_Int"),
        FfiCall.Fn2(PredefImpl.shift_left_Int(_, _))
      )
      .add(
        PredefName.external("and_Int"),
        FfiCall.Fn2(PredefImpl.and_Int(_, _))
      )
      .add(PredefName.external("or_Int"), FfiCall.Fn2(PredefImpl.or_Int(_, _)))
      .add(
        PredefName.external("xor_Int"),
        FfiCall.Fn2(PredefImpl.xor_Int(_, _))
      )
      .add(PredefName.external("not_Int"), FfiCall.Fn1(PredefImpl.not_Int(_)))
      .add(
        PredefName.external("popcount_Int"),
        FfiCall.Fn1(PredefImpl.popcount_Int(_))
      )
      .add(
        PredefName.external("int_to_String"),
        FfiCall.Fn1(PredefImpl.int_to_String(_))
      )
      .add(
        PredefName.external("string_to_Int"),
        FfiCall.Fn1(PredefImpl.string_to_Int(_))
      )
      .add(
        PredefName.external("cmp_String"),
        FfiCall.Fn2(PredefImpl.cmp_String(_, _))
      )
      .add(
        PredefName.external("concat_String"),
        FfiCall.Fn1(PredefImpl.concat_String(_))
      )
      .add(
        PredefName.external("char_to_String"),
        FfiCall.Fn1(PredefImpl.char_to_String(_))
      )
      .add(
        PredefName.external("char_to_Int"),
        FfiCall.Fn1(PredefImpl.char_to_Int(_))
      )
      .add(
        PredefName.external("cmp_Char"),
        FfiCall.Fn2(PredefImpl.cmp_Char(_, _))
      )
      .add(
        PredefName.external("eq_Char"),
        FfiCall.Fn2(PredefImpl.eq_Char(_, _))
      )
      .add(
        PredefName.external("char_List_to_String"),
        FfiCall.Fn1(PredefImpl.char_List_to_String(_))
      )
      .add(
        PredefName.external("int_to_Char"),
        FfiCall.Fn1(PredefImpl.int_to_Char(_))
      )
      .add(
        PredefName.external("partition_String"),
        FfiCall.Fn2(PredefImpl.partitionString(_, _))
      )
      .add(
        PredefName.external("rpartition_String"),
        FfiCall.Fn2(PredefImpl.rightPartitionString(_, _))
      )
      .add(
        PredefName.external("uncons_String"),
        FfiCall.Fn1(PredefImpl.uncons_String(_))
      )
      .add(
        PredefName.external("tail_or_empty_String"),
        FfiCall.Fn1(PredefImpl.tail_or_empty_String(_))
      )
      .add(
        ArrayPackage.external("empty_Array"),
        FfiCall.Const(PredefImpl.emptyArray)
      )
      .add(
        ArrayPackage.external("oversized_range"),
        FfiCall.Fn1(PredefImpl.oversized_range(_))
      )
      .add(
        ProtoWirePackage.external("oversized_payload"),
        FfiCall.Fn2(PredefImpl.oversized_payload(_, _))
      )
      .add(
        ArrayPackage.external("tabulate_Array"),
        FfiCall.Fn2(PredefImpl.tabulate_Array(_, _))
      )
      .add(
        ArrayPackage.external("list_to_Array"),
        FfiCall.Fn1(PredefImpl.list_to_Array(_))
      )
      .add(
        ArrayPackage.external("array_to_List"),
        FfiCall.Fn1(PredefImpl.array_to_List(_))
      )
      .add(
        ArrayPackage.external("length_Array"),
        FfiCall.Fn1(PredefImpl.length_Array(_))
      )
      .add(
        ArrayPackage.external("get_map_Array"),
        FfiCall.Fn4(PredefImpl.get_map_Array(_, _, _, _))
      )
      .add(
        ArrayPackage.external("get_or_Array"),
        FfiCall.Fn3(PredefImpl.get_or_Array(_, _, _))
      )
      .add(
        ArrayPackage.external("foldl_with_index_Array"),
        FfiCall.Fn3(PredefImpl.foldl_with_index_Array(_, _, _))
      )
      .add(
        ArrayPackage.external("foldl_Array"),
        FfiCall.Fn3(PredefImpl.foldl_Array(_, _, _))
      )
      .add(
        ArrayPackage.external("foldr_Array"),
        FfiCall.Fn3(PredefImpl.foldr_Array(_, _, _))
      )
      .add(
        ArrayPackage.external("map_Array"),
        FfiCall.Fn2(PredefImpl.map_Array(_, _))
      )
      .add(
        ArrayPackage.external("map_with_index_Array"),
        FfiCall.Fn2(PredefImpl.map_with_index_Array(_, _))
      )
      .add(
        ArrayPackage.external("filter_Array"),
        FfiCall.Fn2(PredefImpl.filter_Array(_, _))
      )
      .add(
        ArrayPackage.external("flat_map_Array"),
        FfiCall.Fn2(PredefImpl.flat_map_Array(_, _))
      )
      .add(
        ArrayPackage.external("zip_map_Array"),
        FfiCall.Fn3(PredefImpl.zip_map_Array(_, _, _))
      )
      .add(
        ArrayPackage.external("zip_foldl_Array"),
        FfiCall.Fn4(PredefImpl.zip_foldl_Array(_, _, _, _))
      )
      .add(
        ArrayPackage.external("zip_sumf_Array"),
        FfiCall.Fn3(PredefImpl.zip_sumf_Array(_, _, _))
      )
      .add(
        ArrayPackage.external("sumf_Array"),
        FfiCall.Fn1(PredefImpl.sumf_Array(_))
      )
      .add(
        ArrayPackage.external("sumsqf_Array"),
        FfiCall.Fn1(PredefImpl.sumsqf_Array(_))
      )
      .add(
        ArrayPackage.external("dotf_Array"),
        FfiCall.Fn2(PredefImpl.dotf_Array(_, _))
      )
      .add(
        ArrayPackage.external("set_or_self_Array"),
        FfiCall.Fn3(PredefImpl.set_or_self_Array(_, _, _))
      )
      .add(
        ArrayPackage.external("insert_or_self_Array"),
        FfiCall.Fn3(PredefImpl.insert_or_self_Array(_, _, _))
      )
      .add(
        ArrayPackage.external("remove_or_self_Array"),
        FfiCall.Fn2(PredefImpl.remove_or_self_Array(_, _))
      )
      .add(
        ArrayPackage.external("append_Array"),
        FfiCall.Fn2(PredefImpl.append_Array(_, _))
      )
      .add(
        ArrayPackage.external("sort_Array"),
        FfiCall.Fn2(PredefImpl.sort_Array(_, _))
      )
      .add(
        ArrayPackage.external("concat_all_Array"),
        FfiCall.Fn1(PredefImpl.concat_all_Array(_))
      )
      .add(
        ArrayPackage.external("slice_Array"),
        FfiCall.Fn3(PredefImpl.slice_Array(_, _, _))
      )
      .add(
        ArrayPackage.external("char_Array_to_String"),
        FfiCall.Fn1(PredefImpl.char_Array_to_String(_))
      )
      .add(
        Float64Package.external("abs"),
        FfiCall.Fn1(PredefImpl.abs_Float64(_))
      )
      .add(
        Float64Package.external("acos"),
        FfiCall.Fn1(PredefImpl.acos_Float64(_))
      )
      .add(
        Float64Package.external("asin"),
        FfiCall.Fn1(PredefImpl.asin_Float64(_))
      )
      .add(
        Float64Package.external("atan"),
        FfiCall.Fn1(PredefImpl.atan_Float64(_))
      )
      .add(
        Float64Package.external("atan2"),
        FfiCall.Fn2(PredefImpl.atan2_Float64(_, _))
      )
      .add(
        Float64Package.external("ceil"),
        FfiCall.Fn1(PredefImpl.ceil_Float64(_))
      )
      .add(
        Float64Package.external("cos"),
        FfiCall.Fn1(PredefImpl.cos_Float64(_))
      )
      .add(
        Float64Package.external("cosh"),
        FfiCall.Fn1(PredefImpl.cosh_Float64(_))
      )
      .add(
        Float64Package.external("exp"),
        FfiCall.Fn1(PredefImpl.exp_Float64(_))
      )
      .add(
        Float64Package.external("floor"),
        FfiCall.Fn1(PredefImpl.floor_Float64(_))
      )
      .add(
        Float64Package.external("hypot"),
        FfiCall.Fn2(PredefImpl.hypot_Float64(_, _))
      )
      .add(
        Float64Package.external("log"),
        FfiCall.Fn1(PredefImpl.log_Float64(_))
      )
      .add(
        Float64Package.external("log10"),
        FfiCall.Fn1(PredefImpl.log10_Float64(_))
      )
      .add(
        Float64Package.external("pow"),
        FfiCall.Fn2(PredefImpl.pow_Float64(_, _))
      )
      .add(
        Float64Package.external("sin"),
        FfiCall.Fn1(PredefImpl.sin_Float64(_))
      )
      .add(
        Float64Package.external("sinh"),
        FfiCall.Fn1(PredefImpl.sinh_Float64(_))
      )
      .add(
        Float64Package.external("sqrt"),
        FfiCall.Fn1(PredefImpl.sqrt_Float64(_))
      )
      .add(
        Float64Package.external("tan"),
        FfiCall.Fn1(PredefImpl.tan_Float64(_))
      )
      .add(
        Float64Package.external("tanh"),
        FfiCall.Fn1(PredefImpl.tanh_Float64(_))
      )
      .add(
        Float64Package.external("copy_sign"),
        FfiCall.Fn2(PredefImpl.copySign_Float64(_, _))
      )
      .add(
        Float64Package.external("is_nan"),
        FfiCall.Fn1(PredefImpl.isNaN_Float64(_))
      )
      .add(
        Float64Package.external("is_infinite"),
        FfiCall.Fn1(PredefImpl.isInfinite_Float64(_))
      )
      .add(
        Float64Package.external("float64_to_String"),
        FfiCall.Fn1(PredefImpl.float64_to_String(_))
      )
      .add(
        Float64Package.external("string_to_Float64"),
        FfiCall.Fn1(PredefImpl.string_to_Float64(_))
      )
      .add(
        Float64Package.external("int_bits_to_Float64"),
        FfiCall.Fn1(PredefImpl.int_bits_to_Float64(_))
      )
      .add(
        Float64Package.external("float64_bits_to_Int"),
        FfiCall.Fn1(PredefImpl.float64_bits_to_Int(_))
      )
      .add(
        Float64Package.external("float32_bits_to_Float64"),
        FfiCall.Fn1(PredefImpl.float32_bits_to_Float64(_))
      )
      .add(
        Float64Package.external("float64_to_float32_bits"),
        FfiCall.Fn1(PredefImpl.float64_to_float32_bits(_))
      )
      .add(
        Float64Package.external("float64_to_Int"),
        FfiCall.Fn1(PredefImpl.float64_to_Int(_))
      )
      .add(
        Float64Package.external("int_to_Float64"),
        FfiCall.Fn1(PredefImpl.int_to_Float64(_))
      )
      .add(Int64Package.external("min_value_Int64"), FfiCall.Const(PredefImpl.min_value_Int64))
      .add(Int64Package.external("max_value_Int64"), FfiCall.Const(PredefImpl.max_value_Int64))
      .add(
        Int64Package.external("int_to_Int64"),
        FfiCall.Fn1(PredefImpl.int_to_Int64(_))
      )
      .add(
        Int64Package.external("int_low_bits_to_Int64"),
        FfiCall.Fn1(PredefImpl.int_low_bits_to_Int64(_))
      )
      .add(
        Int64Package.external("int64_to_Int"),
        FfiCall.Fn1(PredefImpl.int64_to_Int(_))
      )
      .add(
        Int64Package.external("int64_to_Float64"),
        FfiCall.Fn1(PredefImpl.int64_to_Float64(_))
      )
      .add(
        Int64Package.external("float64_to_Int64"),
        FfiCall.Fn1(PredefImpl.float64_to_Int64(_))
      )
      .add(
        Int64Package.external("int64_bits_to_Float64"),
        FfiCall.Fn1(PredefImpl.int64_bits_to_Float64(_))
      )
      .add(
        Int64Package.external("float64_bits_to_Int64"),
        FfiCall.Fn1(PredefImpl.float64_bits_to_Int64(_))
      )
      .add(
        Int64Package.external("add_Int64"),
        FfiCall.Fn2(PredefImpl.add_Int64(_, _))
      )
      .add(
        Int64Package.external("sub_Int64"),
        FfiCall.Fn2(PredefImpl.sub_Int64(_, _))
      )
      .add(
        Int64Package.external("mul_Int64"),
        FfiCall.Fn2(PredefImpl.mul_Int64(_, _))
      )
      .add(
        Int64Package.external("div_Int64"),
        FfiCall.Fn2(PredefImpl.div_Int64(_, _))
      )
      .add(
        Int64Package.external("mod_Int64"),
        FfiCall.Fn2(PredefImpl.mod_Int64(_, _))
      )
      .add(
        Int64Package.external("and_Int64"),
        FfiCall.Fn2(PredefImpl.and_Int64(_, _))
      )
      .add(
        Int64Package.external("or_Int64"),
        FfiCall.Fn2(PredefImpl.or_Int64(_, _))
      )
      .add(
        Int64Package.external("xor_Int64"),
        FfiCall.Fn2(PredefImpl.xor_Int64(_, _))
      )
      .add(
        Int64Package.external("not_Int64"),
        FfiCall.Fn1(PredefImpl.not_Int64(_))
      )
      .add(
        Int64Package.external("shift_left_Int64"),
        FfiCall.Fn2(PredefImpl.shift_left_Int64(_, _))
      )
      .add(
        Int64Package.external("shift_right_Int64"),
        FfiCall.Fn2(PredefImpl.shift_right_Int64(_, _))
      )
      .add(
        Int64Package.external("shift_right_unsigned_Int64"),
        FfiCall.Fn2(PredefImpl.shift_right_unsigned_Int64(_, _))
      )
      .add(
        Int64Package.external("popcount_Int64"),
        FfiCall.Fn1(PredefImpl.popcount_Int64(_))
      )
      .add(
        Int64Package.external("eq_Int64"),
        FfiCall.Fn2(PredefImpl.eq_Int64(_, _))
      )
      .add(
        Int64Package.external("cmp_Int64"),
        FfiCall.Fn2(PredefImpl.cmp_Int64(_, _))
      )
      .add(LazyPackage.external("lazy"), FfiCall.Fn1(PredefImpl.lazy_Lazy(_)))
      .add(
        LazyPackage.external("get_Lazy"),
        FfiCall.Fn1(PredefImpl.get_Lazy(_))
      )
      .add(
        EvalPackage.external("eval_loop"),
        FfiCall.Fn1(PredefImpl.eval_loop_Eval(_))
      )
    )

  val evalExternals: Externals =
    addIoCoreExternals(
      pureExternals
      .add(PredefName.external("trace"), FfiCall.Fn2(PredefImpl.trace(_, _)))
      .add(ProgPackage.external("pure"), FfiCall.Fn1(PredefImpl.prog_pure(_)))
      .add(
        ProgPackage.external("raise_error"),
        FfiCall.Fn1(PredefImpl.prog_raise_error(_))
      )
      .add(
        ProgPackage.external("flat_map"),
        FfiCall.Fn2(PredefImpl.prog_flat_map(_, _))
      )
      .add(
        ProgPackage.external("recover"),
        FfiCall.Fn2(PredefImpl.prog_recover(_, _))
      )
      .add(
        ProgPackage.external("observe"),
        FfiCall.Fn1(PredefImpl.prog_observe(_))
      )
      .add(
        ProgPackage.external("new_var"),
        FfiCall.Fn1(PredefImpl.prog_new_var(_))
      )
      .add(
        ProgPackage.external("update"),
        FfiCall.Fn2(PredefImpl.prog_var_update(_, _))
      )
      .add(
        ProgPackage.external("set"),
        FfiCall.Fn2(PredefImpl.prog_var_set(_, _))
      )
      .add(
        ProgPackage.external("get"),
        FfiCall.Fn1(PredefImpl.prog_var_get(_))
      )
      .add(
        ProgPackage.external("swap"),
        FfiCall.Fn2(PredefImpl.prog_var_swap(_, _))
      )
      .add(
        ProgPackage.external("apply_fix"),
        FfiCall.Fn2(PredefImpl.prog_apply_fix(_, _))
      )
      .add(
        ProgConcurrentPackage.external("compute"),
        FfiCall.Fn1(ProgFibers.compute(_))
      )
      .add(
        ProgConcurrentPackage.external("cede"),
        FfiCall.Const(ProgFibers.cede)
      )
      .add(
        ProgConcurrentPackage.external("start"),
        FfiCall.Fn1(ProgFibers.start(_))
      )
      .add(
        ProgConcurrentPackage.external("join_either"),
        FfiCall.Fn2(ProgFibers.joinEither(_, _))
      )
      .add(
        ProgConcurrentPackage.external("wait_fiber"),
        FfiCall.Fn2(ProgFibers.waitFiber(_, _))
      )
      .add(
        ProgConcurrentPackage.external("request_cancel"),
        FfiCall.Fn1(ProgFibers.requestCancel(_))
      )
      .add(
        ProgConcurrentPackage.external("scoped"),
        FfiCall.Fn4(ProgFibers.scoped(_, _, _, _))
      )
    )

  // Preserve the legacy name for existing JVM-oriented callers.
  val jvmExternals: Externals = evalExternals
}

object PredefImpl {

  import Value._
  import dev.bosatsu.BosatsuInt as BInt
  import BInt.*
  private val NaNBitsPrefix = "NaN:0x"

  final case class ArrayValue(data: Array[Value], offset: Int, len: Int) {
    Require(offset >= 0, s"offset must be >= 0: $offset")
    Require(len >= 0, s"len must be >= 0: $len")
    Require(offset + len <= data.length, s"invalid view ($offset, $len)")
  }

  /** A view of `len` bytes at `offset`. Slices share `data`, so it must be
    * immutable storage.
    */
  final case class BytesValue(data: Bytes, offset: Int, len: Int) {
    Require(offset >= 0, s"offset must be >= 0: $offset")
    Require(len >= 0, s"len must be >= 0: $len")
    Require(offset + len <= data.length, s"invalid view ($offset, $len)")

    // Compare the viewed bytes: equal views can sit at different offsets of
    // different storage, and synthesized equality compares `data` by reference.
    override def equals(other: Any): Boolean =
      other match {
        case that: BytesValue =>
          len == that.len && {
            var idx = 0
            while (idx < len && data(offset + idx) == that.data(that.offset + idx))
              idx += 1
            idx == len
          }
        case _ => false
      }

    // Same recurrence as Arrays.hashCode, applied to the view.
    override def hashCode: Int = {
      var hash = 1
      var idx = 0
      while (idx < len) {
        hash = 31 * hash + data(offset + idx)
        idx += 1
      }
      hash
    }
  }

  object Int64Value {
    def apply(value: Long): java.lang.Long =
      java.lang.Long.valueOf(value)
  }

  final case class LazyCell(state: AtomicReference[Either[Value, Value]])

  private val EmptyArrayData: Array[Value] = Array.empty[Value]
  private val EmptyArrayRepr: ArrayValue = ArrayValue(EmptyArrayData, 0, 0)
  val emptyArray: Value = ExternalValue(EmptyArrayRepr)
  private val EmptyBytesRepr: BytesValue = BytesValue(Bytes.empty, 0, 0)
  val emptyBytes: Value = ExternalValue(EmptyBytesRepr)

  private def intRaw(a: Value): Value.BosatsuInt =
    a match {
      case ExternalValue(BInt(v)) => v
      case _                      => sys.error(s"expected integer: $a")
    }

  private def i(a: Value): BigInteger =
    Value.intToBigInteger(intRaw(a))

  private def addInt(a: Value.BosatsuInt, b: Value.BosatsuInt): Value.BosatsuInt =
    a + b

  private def subInt(a: Value.BosatsuInt, b: Value.BosatsuInt): Value.BosatsuInt =
    a - b

  private def mulInt(a: Value.BosatsuInt, b: Value.BosatsuInt): Value.BosatsuInt =
    a * b

  private def andInt(a: Value.BosatsuInt, b: Value.BosatsuInt): Value.BosatsuInt =
    a & b

  private def orInt(a: Value.BosatsuInt, b: Value.BosatsuInt): Value.BosatsuInt =
    a | b

  private def xorInt(a: Value.BosatsuInt, b: Value.BosatsuInt): Value.BosatsuInt =
    a ^ b

  private def notInt(a: Value.BosatsuInt): Value.BosatsuInt =
    ~a

  private def d(a: Value): Double =
    a match {
      case VFloat(v) => v
      case _         => sys.error(s"expected float64: $a")
    }

  private def asInt64(a: Value): Long =
    a.asExternal.toAny match {
      case value: java.lang.Long => value.longValue
      case other             =>
        // $COVERAGE-OFF$
        sys.error(s"expected Int64 external value, found: $other")
      // $COVERAGE-ON$
    }

  private def vi64(v: Long): Value =
    ExternalValue(Int64Value(v))

  private def vf(v: Double): Value =
    VFloat(v)

  private def bool(b: Boolean): Value =
    if (b) True else False

  def compareFloat64Total(a: Double, b: Double): Int = {
    val aNaN = java.lang.Double.isNaN(a)
    val bNaN = java.lang.Double.isNaN(b)
    if (aNaN) {
      if (bNaN) 0 else -1
    } else if (bNaN) {
      1
    } else if (a < b) {
      -1
    } else if (a > b) {
      1
    } else {
      0
    }
  }

  private def copySignDouble(magnitude: Double, sign: Double): Double = {
    val magnitudeBits =
      java.lang.Double.doubleToRawLongBits(magnitude) & 0x7fffffffffffffffL
    val signBits =
      java.lang.Double.doubleToRawLongBits(sign) & 0x8000000000000000L
    java.lang.Double.longBitsToDouble(magnitudeBits | signBits)
  }

  private def unsignedLongToBigInteger(bits: Long): BigInteger =
    if (bits >= 0L) BigInteger.valueOf(bits)
    else BigInteger.valueOf(bits & Long.MaxValue).setBit(63)

  private def toUnsignedHex64(bits: Long): String = {
    val raw = java.lang.Long.toUnsignedString(bits, 16)
    if (raw.length >= 16) raw
    else {
      val zeros = new java.lang.String(Array.fill(16 - raw.length)('0'))
      zeros + raw
    }
  }

  private def parseUnsignedHex64(hex: String): Option[Long] =
    if (hex.length != 16) None
    else {
      try Some(java.lang.Long.parseUnsignedLong(hex, 16))
      catch {
        case _: NumberFormatException => None
      }
    }

  private def parseFloat64String(str: String): Option[Double] = {
    val cleaned =
      if (str.indexOf('_') >= 0) str.filter(_ != '_')
      else str
    val lowered = cleaned.toLowerCase(Locale.ROOT)

    if (lowered.startsWith("nan:0x")) {
      parseUnsignedHex64(cleaned.drop(6))
        .map(java.lang.Double.longBitsToDouble(_))
    } else {
      val normalized =
        lowered match {
          case ".nan" | "nan"                                         => "NaN"
          case "∞" | "+∞" | "infinity" | "+infinity" | "inf" | "+inf" =>
            "Infinity"
          case "-∞" | "-infinity" | "-inf" => "-Infinity"
          case _                           => cleaned
        }
      try Some(java.lang.Double.parseDouble(normalized))
      catch {
        case _: NumberFormatException => None
      }
    }
  }

  // Float64 -> Int rounding follows IEEE-754 ties-to-even. On the JVM the
  // reference implementation is Math.rint, and the C runtime must match it.
  private def finiteDoubleToNearestInt(d: Double): BigInteger = {
    val rounded = java.lang.Math.rint(d)
    if (rounded == 0.0d) BigInteger.ZERO
    else if (rounded >= Long.MinValue.toDouble && rounded <= Long.MaxValue.toDouble)
      BigInteger.valueOf(rounded.toLong)
    else {
      val bits = java.lang.Double.doubleToRawLongBits(rounded)
      val isNegative = (bits >>> 63) == 1L
      val exponentBits = ((bits >>> 52) & 0x7ffL).toInt
      val significandBits = bits & 0x000fffffffffffffL
      val unbiasedExponent = exponentBits - 1023
      val significand =
        if (exponentBits == 0) BigInteger.valueOf(significandBits)
        else BigInteger.valueOf((1L << 52) | significandBits)

      val shift = unbiasedExponent - 52
      val magnitude =
        if (shift >= 0) significand.shiftLeft(shift)
        else significand.shiftRight(-shift)

      if (isNegative) magnitude.negate
      else magnitude
    }
  }

  // Long.MaxValue.toDouble also rounds to 2^63, so the signed Int64 range is
  // best modeled as the exact floating interval [-2^63, 2^63).
  private val Int64LowerInclusiveDouble = Long.MinValue.toDouble
  private val Int64UpperExclusiveDouble = -Int64LowerInclusiveDouble

  // Same ties-to-even contract as finiteDoubleToNearestInt, with the Int64
  // range restriction modeled as the exact floating interval [-2^63, 2^63).
  private def finiteDoubleToNearestInt64(d: Double): Option[Long] = {
    val rounded = java.lang.Math.rint(d)
    if ((rounded < Int64LowerInclusiveDouble) || (rounded >= Int64UpperExclusiveDouble))
      None
    else Some(rounded.toLong)
  }

  private val Int64MinBI = BigInteger.valueOf(Long.MinValue)
  private val Int64MaxBI = BigInteger.valueOf(Long.MaxValue)
  // The shift helpers share one contract. A count of 64 or more shifts out
  // every bit, and a negative count shifts the other way. They compare with
  // -64 before negating so that Long.MinValue needs no special case, and
  // they check the range themselves because the JVM uses only the low six
  // bits of a shift count.
  private[bosatsu] def shiftLeftInt64(value: Long, amount: Long): Long =
    if (amount >= 64L) 0L
    else if (amount >= 0L) value << amount.toInt
    else shiftRightInt64(value, if (amount <= -64L) 64L else -amount)

  private[bosatsu] def shiftRightInt64(value: Long, amount: Long): Long =
    if (amount >= 64L) { if (value < 0L) -1L else 0L }
    else if (amount >= 0L) value >> amount.toInt
    else shiftLeftInt64(value, if (amount <= -64L) 64L else -amount)

  private[bosatsu] def shiftRightUnsignedInt64(value: Long, amount: Long): Long =
    if (amount >= 64L) 0L
    else if (amount >= 0L) value >>> amount.toInt
    else shiftLeftInt64(value, if (amount <= -64L) 64L else -amount)

  private[bosatsu] def floorDivInt64(left: Long, right: Long): Long =
    if (right == 0L) 0L
    else if ((left == Long.MinValue) && (right == -1L)) Long.MinValue
    else {
      val quot = left / right
      val rem = left % right
      if ((rem != 0L) && ((left ^ right) < 0L)) quot - 1L
      else quot
    }

  private[bosatsu] def floorModInt64(left: Long, right: Long): Long =
    if (right == 0L) left
    else if ((left == Long.MinValue) && (right == -1L)) 0L
    else {
      val rem = left % right
      if ((rem != 0L) && ((left ^ right) < 0L)) rem + right
      else rem
    }

  private def asArray(a: Value): ArrayValue =
    a.asExternal.toAny match {
      case arr: ArrayValue => arr
      case other           =>
        // $COVERAGE-OFF$
        sys.error(s"expected array external value, found: $other")
      // $COVERAGE-ON$
    }

  private def asBytes(a: Value): BytesValue =
    a.asExternal.toAny match {
      case bytes: BytesValue => bytes
      case other             =>
        // $COVERAGE-OFF$
        sys.error(s"expected bytes external value, found: $other")
      // $COVERAGE-ON$
    }

  private def asLazy(a: Value): LazyCell =
    a.asExternal.toAny match {
      case lazyCell: LazyCell => lazyCell
      case other              =>
        // $COVERAGE-OFF$
        sys.error(s"expected lazy external value, found: $other")
      // $COVERAGE-ON$
    }

  private def asVar(a: Value): AtomicReference[Value] =
    a.asExternal.toAny match {
      case cell: AtomicReference[?] =>
        cell.asInstanceOf[AtomicReference[Value]]
      case other                    =>
        // $COVERAGE-OFF$
        sys.error(s"expected var external value, found: $other")
      // $COVERAGE-ON$
    }

  private def normalizeByte(intValue: Value.BosatsuInt): Byte =
    (Value.intToBigInteger(intValue).intValue() & 0xff).toByte

  private def byteToIntValue(byte: Byte): Value =
    VInt(byte.toInt & 0xff)

  // The 256 unsigned byte values, so reading a byte allocates nothing.
  private val ByteInt64Values: Array[Value] =
    Array.tabulate(256)(byte => vi64(byte.toLong))

  private def byteToInt64Value(byte: Byte): Value =
    ByteInt64Values(byte.toInt & 0xff)

  def lazy_Lazy(fn: Value): Value =
    ExternalValue(LazyCell(new AtomicReference(Left(fn))))

  def get_Lazy(cellValue: Value): Value = {
    val cell = asLazy(cellValue)

    @annotation.tailrec
    def loop: Value =
      cell.state.get() match {
        case Right(value) =>
          value
        case left @ Left(thunk) =>
          val value = callFn1(thunk, UnitValue)
          // If another thread wins the race, read the stored value.
          if (cell.state.compareAndSet(left, Right(value))) value
          else loop
      }

    loop
  }

  private def evalLeaf_Eval(leaf: Value): Value = {
    val sum = leaf.asSum
    sum.variant match {
      case EvalLeafTagDone =>
        sum.value.get(0)
      case EvalLeafTagLazyLeaf =>
        get_Lazy(sum.value.get(0))
      case EvalLeafTagAlways =>
        callFn1(sum.value.get(0), UnitValue)
      case other =>
        sys.error(s"invalid Eval.Leaf tag: $other")
    }
  }

  private def evalStackLast_Eval(fn: Value): Value =
    SumValue(EvalStackTagLast, ProductValue.single(fn))

  private def evalStackMore_Eval(first: Value, rest: Value): Value =
    SumValue(EvalStackTagMore, ProductValue.fromList(first :: rest :: Nil))

  def eval_loop_Eval(loopValue: Value): Value = {
    val init = loopValue.asSum
    var runEval = init.variant match {
      case EvalLoopTagRunStack => false
      case EvalLoopTagRunEval  => true
      case other               => sys.error(s"invalid Eval.Loop tag: $other")
    }
    var current = init.value.get(0)
    var stack = init.value.get(1)

    while (true) {
      if (runEval) {
        val eval = current.asSum
        eval.variant match {
          case EvalTagPure =>
            current = evalLeaf_Eval(eval.value.get(0))
            runEval = false

          case EvalTagFlatMap =>
            val prev = eval.value.get(0)
            val fn = eval.value.get(1)
            current = prev
            stack = evalStackMore_Eval(fn, stack)
            runEval = true

          case other =>
            sys.error(s"invalid Eval tag: $other")
        }
      } else {
        val stackSum = stack.asSum
        stackSum.variant match {
          case EvalStackTagLast =>
            val fn = stackSum.value.get(0)
            val nextEval = callFn1(fn, current).asSum
            nextEval.variant match {
              case EvalTagPure =>
                return evalLeaf_Eval(nextEval.value.get(0))

              case EvalTagFlatMap =>
                val prev = nextEval.value.get(0)
                val flatMapFn = nextEval.value.get(1)
                current = prev
                stack = evalStackLast_Eval(flatMapFn)
                runEval = true

              case other =>
                sys.error(s"invalid Eval tag: $other")
            }

          case EvalStackTagMore =>
            val firstFn = stackSum.value.get(0)
            current = callFn1(firstFn, current)
            stack = stackSum.value.get(1)
            runEval = true

          case other =>
            sys.error(s"invalid Eval.Stack tag: $other")
        }
      }
    }

    // unreachable
    UnitValue
  }

  def add(a: Value, b: Value): Value =
    ExternalValue(addInt(intRaw(a), intRaw(b)))

  def addf(a: Value, b: Value): Value =
    vf(d(a) + d(b))

  def divBigInteger(a: BigInteger, b: BigInteger): BigInteger =
    if (b == BigInteger.ZERO) BigInteger.ZERO
    else if (b == BigInteger.ONE) a
    else {
      val mod = modBigInteger(a, b)
      a.subtract(mod).divide(b)
    }

  def divModBigInteger(a: BigInteger, b: BigInteger): (BigInteger, BigInteger) =
    if (b == BigInteger.ZERO) (BigInteger.ZERO, a)
    else if (b == BigInteger.ONE) (a, BigInteger.ZERO)
    else if (b == BigInteger.ONE.negate()) (a.negate(), BigInteger.ZERO)
    else {
      val mod = modBigInteger(a, b)
      val div = a.subtract(mod).divide(b)
      (div, mod)
    }

  def modBigInteger(a: BigInteger, b: BigInteger): BigInteger = {
    val s = b.signum
    if (s == 0) a
    else if (s > 0) a.mod(b)
    else {
      // java does not support negative modulus
      // d = a / b
      // we want a = d * b + (a % b)
      // and sign of (a % b).signum == b.signum
      // so (a % b) = a - d * b
      val res0 = a.remainder(b)
      val sr = res0.signum
      if (sr == 0) res0
      else if (res0.signum == s) res0
      else res0.add(b)
    }
  }

  def div(a: Value, b: Value): Value =
    VInt(divBigInteger(i(a), i(b)))

  def div_mod(a: Value, b: Value): Value = {
    val (div, mod) = divModBigInteger(i(a), i(b))
    Value.Tuple(VInt(div), VInt(mod))
  }

  def divf(a: Value, b: Value): Value =
    vf(d(a) / d(b))

  def sub(a: Value, b: Value): Value =
    ExternalValue(subInt(intRaw(a), intRaw(b)))

  def subf(a: Value, b: Value): Value =
    vf(d(a) - d(b))

  def mul(a: Value, b: Value): Value =
    ExternalValue(mulInt(intRaw(a), intRaw(b)))

  def mulf(a: Value, b: Value): Value =
    vf(d(a) * d(b))

  def eq_Int(a: Value, b: Value): Value =
    if (Value.intEq(intRaw(a), intRaw(b))) True else False

  def cmp_Int(a: Value, b: Value): Value =
    Comparison.fromInt(Value.intCompare(intRaw(a), intRaw(b)))

  def cmp_Float64(a: Value, b: Value): Value =
    Comparison.fromInt(compareFloat64Total(d(a), d(b)))

  def eq_Float64(a: Value, b: Value): Value = {
    val da = d(a)
    val db = d(b)
    bool((da == db) || (java.lang.Double.isNaN(da) && java.lang.Double.isNaN(db)))
  }

  def abs_Float64(a: Value): Value = vf(java.lang.Math.abs(d(a)))
  def acos_Float64(a: Value): Value = vf(java.lang.Math.acos(d(a)))
  def asin_Float64(a: Value): Value = vf(java.lang.Math.asin(d(a)))
  def atan_Float64(a: Value): Value = vf(java.lang.Math.atan(d(a)))
  def atan2_Float64(a: Value, b: Value): Value =
    vf(java.lang.Math.atan2(d(a), d(b)))
  def ceil_Float64(a: Value): Value = vf(java.lang.Math.ceil(d(a)))
  def cos_Float64(a: Value): Value = vf(java.lang.Math.cos(d(a)))
  def cosh_Float64(a: Value): Value = vf(java.lang.Math.cosh(d(a)))
  def exp_Float64(a: Value): Value = vf(java.lang.Math.exp(d(a)))
  def floor_Float64(a: Value): Value = vf(java.lang.Math.floor(d(a)))
  def hypot_Float64(a: Value, b: Value): Value =
    vf(java.lang.Math.hypot(d(a), d(b)))
  def log_Float64(a: Value): Value = vf(java.lang.Math.log(d(a)))
  def log10_Float64(a: Value): Value = vf(java.lang.Math.log10(d(a)))
  def pow_Float64(a: Value, b: Value): Value =
    vf(powFloat64(d(a), d(b)))

  /** pow as C99 defines it (Annex F.9.4.4), which the Python and C backends
    * call. java.lang.Math.pow (and JavaScript's Math.pow on Scala.js) gives
    * NaN for pow(1.0, y) when y is NaN or ±∞, and for pow(-1.0, ±∞), where
    * C99 gives 1.0. Their other special cases, for zero, infinite and NaN
    * arguments, already agree.
    */
  def powFloat64(x: Double, y: Double): Double =
    if ((x == 1.0d) || ((x == -1.0d) && java.lang.Double.isInfinite(y))) 1.0d
    else java.lang.Math.pow(x, y)
  def sin_Float64(a: Value): Value = vf(java.lang.Math.sin(d(a)))
  def sinh_Float64(a: Value): Value = vf(java.lang.Math.sinh(d(a)))
  def sqrt_Float64(a: Value): Value = vf(java.lang.Math.sqrt(d(a)))
  def tan_Float64(a: Value): Value = vf(java.lang.Math.tan(d(a)))
  def tanh_Float64(a: Value): Value = vf(java.lang.Math.tanh(d(a)))
  def copySign_Float64(a: Value, b: Value): Value =
    vf(copySignDouble(d(a), d(b)))
  def isNaN_Float64(a: Value): Value =
    bool(java.lang.Double.isNaN(d(a)))
  def isInfinite_Float64(a: Value): Value =
    bool(java.lang.Double.isInfinite(d(a)))
  def float64_to_String(a: Value): Value = {
    val bits = java.lang.Double.doubleToRawLongBits(d(a))
    val value = java.lang.Double.longBitsToDouble(bits)
    if (java.lang.Double.isNaN(value))
      Value.Str(s"${NaNBitsPrefix}${toUnsignedHex64(bits)}")
    else
      Value.Str(Lit.Float64.toLiteralString(Lit.Float64.fromRawLongBits(bits)))
  }
  def string_to_Float64(a: Value): Value =
    a match {
      case Value.Str(s) =>
        parseFloat64String(s) match {
          case Some(v) => Value.VOption.some(vf(v))
          case None    => Value.VOption.none
        }
      case other => sys.error(s"type error: $other")
    }
  def int_bits_to_Float64(a: Value): Value =
    vf(java.lang.Double.longBitsToDouble(i(a).longValue()))
  def float64_bits_to_Int(a: Value): Value =
    Value.VInt(
      unsignedLongToBigInteger(java.lang.Double.doubleToRawLongBits(d(a)))
    )
  def float32_bits_to_Float64(a: Value): Value =
    // Interpret Int as an IEEE754 binary32 bit pattern (not byte-ordered data).
    vf(
      java.lang.Float
        .intBitsToFloat(i(a).intValue())
        .toDouble
    )
  def float64_to_float32_bits(a: Value): Value = {
    // Return raw IEEE754 binary32 bits as an unsigned Int value.
    val bits = java.lang.Float.floatToRawIntBits(d(a).toFloat)
    val unsigned = java.lang.Integer.toUnsignedLong(bits)
    Value.VInt(BigInteger.valueOf(unsigned))
  }
  def float64_to_Int(a: Value): Value = {
    val value = d(a)
    if (java.lang.Double.isFinite(value))
      Value.VOption.some(Value.VInt(finiteDoubleToNearestInt(value)))
    else Value.VOption.none
  }
  def int_to_Float64(a: Value): Value =
    vf(intRaw(a).toDouble)

  val min_value_Int64: Value = vi64(Long.MinValue)
  val max_value_Int64: Value = vi64(Long.MaxValue)

  def int_to_Int64(a: Value): Value = {
    val value = i(a)
    if ((value.compareTo(Int64MinBI) >= 0) && (value.compareTo(Int64MaxBI) <= 0))
      Value.VOption.some(vi64(value.longValue()))
    else Value.VOption.none
  }

  def int_low_bits_to_Int64(a: Value): Value =
    vi64(i(a).longValue())

  def int64_to_Int(a: Value): Value =
    Value.VInt(BigInteger.valueOf(asInt64(a)))

  def int64_to_Float64(a: Value): Value =
    int_to_Float64(int64_to_Int(a))

  def float64_to_Int64(a: Value): Value = {
    val value = d(a)
    if (java.lang.Double.isFinite(value))
      finiteDoubleToNearestInt64(value) match {
        case Some(v) => Value.VOption.some(vi64(v))
        case None    => Value.VOption.none
      }
    else Value.VOption.none
  }

  def int64_bits_to_Float64(a: Value): Value =
    vf(java.lang.Double.longBitsToDouble(asInt64(a)))

  // The raw bits: the JVM keeps a NaN's payload, though the library does
  // not promise that on every platform.
  def float64_bits_to_Int64(a: Value): Value =
    vi64(java.lang.Double.doubleToRawLongBits(d(a)))

  def add_Int64(a: Value, b: Value): Value =
    vi64(asInt64(a) + asInt64(b))

  def sub_Int64(a: Value, b: Value): Value =
    vi64(asInt64(a) - asInt64(b))

  def mul_Int64(a: Value, b: Value): Value =
    vi64(asInt64(a) * asInt64(b))

  def div_Int64(a: Value, b: Value): Value =
    vi64(floorDivInt64(asInt64(a), asInt64(b)))

  def mod_Int64(a: Value, b: Value): Value =
    vi64(floorModInt64(asInt64(a), asInt64(b)))

  def and_Int64(a: Value, b: Value): Value =
    vi64(asInt64(a) & asInt64(b))

  def or_Int64(a: Value, b: Value): Value =
    vi64(asInt64(a) | asInt64(b))

  def xor_Int64(a: Value, b: Value): Value =
    vi64(asInt64(a) ^ asInt64(b))

  def not_Int64(a: Value): Value =
    vi64(~asInt64(a))

  def shift_left_Int64(a: Value, b: Value): Value =
    vi64(shiftLeftInt64(asInt64(a), asInt64(b)))

  def shift_right_Int64(a: Value, b: Value): Value =
    vi64(shiftRightInt64(asInt64(a), asInt64(b)))

  def shift_right_unsigned_Int64(a: Value, b: Value): Value =
    vi64(shiftRightUnsignedInt64(asInt64(a), asInt64(b)))

  def popcount_Int64(a: Value): Value =
    vi64(java.lang.Long.bitCount(asInt64(a)).toLong)

  def eq_Int64(a: Value, b: Value): Value =
    bool(asInt64(a) == asInt64(b))

  def cmp_Int64(a: Value, b: Value): Value =
    Comparison.fromInt(
      java.lang.Long.compare(asInt64(a), asInt64(b))
    )

  def mod_Int(a: Value, b: Value): Value =
    VInt(modBigInteger(i(a), i(b)))

  def gcdBigInteger(a: BigInteger, b: BigInteger): BigInteger = {
    @annotation.tailrec
    def gcd(a: BigInteger, b: BigInteger): BigInteger =
      if (b == BigInteger.ZERO) a
      else {
        gcd(b, modBigInteger(a, b))
      }

    if (b.signum > 0) a.gcd(b)
    else gcd(a, b)
  }

  def gcd_Int(a: Value, b: Value): Value =
    VInt(gcdBigInteger(i(a), i(b)))

  private val MaxIntBI = BigInteger.valueOf(Int.MaxValue.toLong)

  private val EvalLeafTagDone = 0
  private val EvalLeafTagLazyLeaf = 1
  private val EvalLeafTagAlways = 2

  private val EvalTagPure = 0
  private val EvalTagFlatMap = 1

  private val EvalStackTagLast = 0
  private val EvalStackTagMore = 1

  private val EvalLoopTagRunStack = 0
  private val EvalLoopTagRunEval = 1

  private val ProgTagPure = ProgFibers.TagPure
  private val ProgTagRaise = ProgFibers.TagRaise
  private val ProgTagFlatMap = ProgFibers.TagFlatMap
  private val ProgTagRecover = ProgFibers.TagRecover
  private val ProgTagApplyFix = ProgFibers.TagApplyFix
  private val ProgTagEffect = ProgFibers.TagEffect
  // Atomic writes provide a backend-side consume barrier for benchmark values.
  private val observedProgValueSink: AtomicReference[Value] =
    new AtomicReference(UnitValue)

  private val IOErrorTagInvalidArgument = 12
  private val IOErrorTagInvalidUtf8 = 13

  // Capture the stream at the start of each evaluation. A later System.setIn
  // must not reuse this run's pushback bytes or its read state.
  private final class ProgramInput(val stream: InputStream) {
    val used = new AtomicBoolean(false)
    lazy val cursor = new PushbackInputStream(stream, 3)
  }

  // hostStdio says where the three standard handles lead. When true, the
  // run reads the stdin of this process and its caller writes what the run
  // printed to the stdout and stderr of this process. When false, the run
  // reads a string and hands its output back as strings, so none of the
  // three is a terminal.
  private final case class ProgRuntimeState(
      input: Option[ProgramInput],
      stdout: StringBuilder,
      stderr: StringBuilder,
      hostStdio: Boolean
  )

  final case class ProgRunResult(
      result: Either[Value, Value],
      stdout: String,
      stderr: String
  )

  private val currentProgRuntime: DynamicVariable[Option[ProgRuntimeState]] =
    new DynamicVariable(None)

  private def callFn1(fn: Value, arg: Value): Value =
    fn.asFn(NonEmptyList(arg, Nil))

  private def ioerror_known(tag: Int, context: String): Value =
    SumValue(tag, ProductValue.single(Str(hostText(context))))

  private[bosatsu] def ioerror_invalid_argument(context: String): Value =
    ioerror_known(IOErrorTagInvalidArgument, context)

  private def ioerror_invalid_utf8(context: String): Value =
    ioerror_known(IOErrorTagInvalidUtf8, context)

  private[bosatsu] def prog_effect(arg: Value, fn: Value => Value): Value =
    SumValue(
      ProgTagEffect,
      ProductValue.fromList(
        arg :: FnValue { case NonEmptyList(a, _) => fn(a) } :: Nil
      )
    )

  def prog_pure(a: Value): Value =
    SumValue(ProgTagPure, ProductValue.single(a))

  def prog_raise_error(e: Value): Value =
    SumValue(ProgTagRaise, ProductValue.single(e))

  // Keep the program tree as written. The fiber loop pushes one frame
  // per bind, so a chain nested on the left costs heap, not JVM stack,
  // and each runner spends its turn budget at the same points.
  def prog_flat_map(prog: Value, fn: Value): Value =
    SumValue(ProgTagFlatMap, ProductValue.fromList(prog :: fn :: Nil))

  def prog_recover(prog: Value, fn: Value): Value =
    SumValue(ProgTagRecover, ProductValue.fromList(prog :: fn :: Nil))

  def prog_apply_fix(a: Value, fn: Value): Value =
    SumValue(ProgTagApplyFix, ProductValue.fromList(a :: fn :: Nil))

  def prog_observe(a: Value): Value =
    prog_effect(
      a,
      observed => {
        observedProgValueSink.set(observed)
        // Clear quickly so long benchmark loops do not retain observed values.
        observedProgValueSink.set(UnitValue)
        prog_pure(UnitValue)
      }
    )

  def prog_new_var(a: Value): Value =
    prog_effect(
      a,
      initial => prog_pure(ExternalValue(new AtomicReference[Value](initial)))
    )

  def prog_var_get(cellValue: Value): Value =
    prog_effect(cellValue, cell => prog_pure(asVar(cell).get()))

  def prog_var_set(cellValue: Value, newValue: Value): Value =
    prog_effect2(
      cellValue,
      newValue,
      (cell, value) => {
        asVar(cell).set(value)
        prog_pure(UnitValue)
      }
    )

  def prog_var_swap(cellValue: Value, newValue: Value): Value =
    prog_effect2(
      cellValue,
      newValue,
      (cell, value) => prog_pure(asVar(cell).getAndSet(value))
    )

  def prog_var_update(cellValue: Value, fn: Value): Value =
    prog_effect2(
      cellValue,
      fn,
      (cellValue0, updateFn) => {
        val cell = asVar(cellValue0)

        @annotation.tailrec
        def loop(): Value = {
          val current = cell.get()
          callFn1(updateFn, current) match {
            case pair: ProductValue if pair.values.length == 2 =>
              val next = pair.get(0)
              val result = pair.get(1)
              // CAS retries may invoke updateFn more than once under contention.
              if (cell.compareAndSet(current, next)) prog_pure(result)
              else loop()
            case other =>
              sys.error(s"invalid Prog.update result: $other")
          }
        }

        loop()
      }
    )

  private def utf8CharAt(bytes: BytesValue, idx: Int): Option[String] =
    if (idx < 0 || idx >= bytes.len) None
    else {
      val start = bytes.offset + idx
      val b0 = bytes.data(start).toInt & 0xff

      def continuation(offset: Int): Option[Int] = {
        val b = bytes.data(start + offset).toInt & 0xff
        if ((b & 0xc0) == 0x80) Some(b) else None
      }

      val codePoint =
        if ((b0 & 0x80) == 0) Some(b0)
        else if ((b0 & 0xe0) == 0xc0) {
          if (idx + 2 > bytes.len) None
          else
            for {
              b1 <- continuation(1)
              cp = ((b0 & 0x1f) << 6) | (b1 & 0x3f)
              if cp >= 0x80
            } yield cp
        } else if ((b0 & 0xf0) == 0xe0) {
          if (idx + 3 > bytes.len) None
          else
            for {
              b1 <- continuation(1)
              b2 <- continuation(2)
              cp = ((b0 & 0x0f) << 12) | ((b1 & 0x3f) << 6) | (b2 & 0x3f)
              if cp >= 0x800
              if cp < 0xd800 || cp > 0xdfff
            } yield cp
        } else if ((b0 & 0xf8) == 0xf0) {
          if (idx + 4 > bytes.len) None
          else
            for {
              b1 <- continuation(1)
              b2 <- continuation(2)
              b3 <- continuation(3)
              cp = ((b0 & 0x07) << 18) |
                ((b1 & 0x3f) << 12) |
                ((b2 & 0x3f) << 6) |
                (b3 & 0x3f)
              if cp >= 0x10000
              if cp <= 0x10ffff
            } yield cp
        } else None

      codePoint.map(cp => new String(Character.toChars(cp)))
    }

  private def programInput: Option[ProgramInput] =
    currentProgRuntime.value.flatMap(_.input)

  private[bosatsu] def runtimeStdin: Option[InputStream] =
    programInput.map(_.stream)

  // Outside a run the standard handles are the streams of this process.
  private[bosatsu] def runtimeHostStdio: Boolean =
    currentProgRuntime.value.forall(_.hostStdio)

  private[bosatsu] def runtimeAppendStdout(text: String): Boolean =
    currentProgRuntime.value match {
      case Some(runtime) =>
        runtime.stdout.append(text)
        true
      case None          =>
        false
    }

  private[bosatsu] def runtimeAppendStderr(text: String): Boolean =
    currentProgRuntime.value match {
      case Some(runtime) =>
        runtime.stderr.append(text)
        true
      case None          =>
        false
    }

  private val IOErrorTagNotFound = 0
  private val IOErrorTagAccessDenied = 1
  private val IOErrorTagAlreadyExists = 2
  private val IOErrorTagNotDirectory = 3
  private val IOErrorTagNotEmpty = 5
  private val IOErrorTagCrossDeviceLink = 8
  private val IOErrorTagBadFileDescriptor = 14
  private val IOErrorTagInterrupted = 15
  private val IOErrorTagBrokenPipe = 18
  private val IOErrorTagUnsupported = 19
  private val IOErrorTagOther = 20

  private val OneBillionBI = BigInteger.valueOf(1000000000L)
  private val LongMaxBI = BigInteger.valueOf(Long.MaxValue)
  private val PosixModeMask = 4095
  private val UnixStatAttributeView =
    "unix:size,lastModifiedTime,isRegularFile,isDirectory,isSymbolicLink,mode"

  sealed private trait HandleValue derives CanEqual
  private case object HandleStdin extends HandleValue
  private case object HandleStdout extends HandleValue
  private case object HandleStderr extends HandleValue
  // A handle or child that a run can own keeps its entry in that run's
  // registry and ends it at its close or collection.
  sealed private trait RunOwned {
    var owner: ProgFibers.Ownership = ProgFibers.unowned
  }

  final private case class DirectoryHandle(
      stream: SecureDirectoryStream[JPath],
      var closed: Boolean
  ) extends HandleValue
      with RunOwned
  final private class ChannelHandle(
      val channel: SeekableByteChannel,
      val readable: Boolean,
      val writable: Boolean
  ) extends HandleValue
      with RunOwned {
    final private class Input
        extends PushbackInputStream(Channels.newInputStream(channel), 3) {
      def pending: Int = buf.length - pos
    }
    private var in = new Input
    private val out = Channels.newOutputStream(channel)
    def input: PushbackInputStream = in
    def logicalPosition: Long = channel.position() - in.pending
    def seek(offset: Long): Unit = {
      val _ = channel.position(offset)
      in = new Input
    }
    def output: OutputStream = {
      if (in.pending > 0) seek(logicalPosition)
      out
    }
    def borrowable: Boolean =
      try { val _ = channel.position(); true }
      catch { case NonFatal(_) => false }
  }

  final private case class ReaderHandle(
      input: PushbackInputStream,
      var closed: Boolean
  ) extends HandleValue
      with RunOwned
  final private case class WriterHandle(
      output: OutputStream,
      var closed: Boolean
  ) extends HandleValue
      with RunOwned

  // java.lang.Process already retains its final status. The copy tasks for
  // borrowed handles must also finish before wait returns the handle to use.
  final private class ProcessValue(
      process: JProcess,
      copies: List[FutureTask[Unit]]
  ) extends RunOwned {
    private def observe[A](context: String)(fn: => A): Either[Value, A] =
      try Right(fn)
      catch {
        case _: InterruptedException =>
          Thread.currentThread().interrupt()
          Left(ioerror_known(IOErrorTagInterrupted, s"$context interrupted"))
        case NonFatal(t) => Left(ioerror_from_throwable(context, t))
      }

    // A failed redirection must not return ownership of the other handles
    // to the caller while their copy tasks are still writing.
    private def finishCopies(): Unit = {
      var failure = Option.empty[Throwable]
      copies.foreach { task =>
        try task.get()
        catch {
          case e: ExecutionException =>
            if (failure.isEmpty) failure = Some(Option(e.getCause).getOrElse(e))
        }
      }
      failure.foreach(throw _)
    }

    def waitForExitCode(): Either[Value, Int] =
      observe("wait") {
        val code = process.waitFor()
        finishCopies()
        code
      }

    // The direct child owns the status. A pipe copy cannot make an exited
    // process appear to be running. wait also returns ownership of handles.
    def pollExitCode(): Either[Value, Option[Int]] =
      observe("poll") {
        if (process.isAlive) None else Some(process.exitValue())
      }

    def waitForExitCodeTimeout(nanos: BigInteger): Either[Value, Option[Int]] =
      if (nanos.signum <= 0) pollExitCode()
      else
        observe("wait_timeout") {
          val budget = nanos.min(LongMaxBI).longValue
          if (process.waitFor(budget, TimeUnit.NANOSECONDS))
            Some(process.exitValue())
          else None
        }

    // Do not hold a lock across waitFor or close a pipe that a copy task
    // might be blocked writing. The parent owns the returned pipe handles.
    def stopProcess(force: Boolean): Either[Value, Boolean] =
      observe(if (force) "kill" else "terminate") {
        if (!process.isAlive) false
        else if (force) process.toHandle.destroyForcibly()
        else process.toHandle.destroy()
      }

    // The child has exited and no copy task still uses a handle it
    // borrowed. The JDK collects the status of an exited child itself, so
    // nothing of this child is left for a run to stop or wait for.
    def settled: Boolean = !process.isAlive && copies.forall(_.isDone)

    // The two steps of a run's teardown. A run that ends has no grace
    // period to offer: the program had its chance to stop the child.
    // Signal through the handle, as stopProcess does: Process.destroyForcibly
    // also closes the child's streams, and a copy task still has output
    // of the child to deliver from them.
    // A refused request with the child still alive is a failure: nothing
    // would bound the wait for that child.
    def killNow(): Unit =
      if (process.isAlive && !process.toHandle.destroyForcibly() && process.isAlive)
        throw new IllegalStateException("the host refused to kill the child")

    // Return only when the child is gone and its copy tasks have stopped,
    // so the run can close the handles they borrowed. A copy failure is
    // an error of the program's wait, which this program never asked for.
    // An interrupt cannot shorten the wait for a killed child. It stays
    // pending for the caller of the run.
    def reap(): Unit = {
      var interrupted = false
      var gone = false
      while (!gone) {
        try {
          val _ = process.waitFor()
          copies.foreach { task =>
            try task.get()
            catch { case _: ExecutionException => () }
          }
          gone = true
        } catch {
          case _: InterruptedException => interrupted = true
        }
      }
      if (interrupted) Thread.currentThread().interrupt()
    }
  }

  private val defaultPathSep: String =
    if (Platform.detectOs() eq OsPlatformId.Windows) "\\"
    else "/"

  val core_path_sep: Value = Str(defaultPathSep)
  val core_stdin: Value = ExternalValue(HandleStdin)
  val core_stdout: Value = ExternalValue(HandleStdout)
  val core_stderr: Value = ExternalValue(HandleStderr)

  // System.in can hold unread bytes that an inherited descriptor bypasses.
  private lazy val defaultStdin = new ProgramInput(System.in)
  private def stdinInput: ProgramInput = programInput.getOrElse(defaultStdin)
  private def stdinBytes: PushbackInputStream = {
    val in = stdinInput
    in.used.set(true)
    in.cursor
  }

  // Host strings can contain isolated UTF-16 surrogates. Only diagnostic
  // text and argv (which has no error channel) may replace them.
  def isUnicode(text: String): Boolean = {
    var i = 0
    while (i < text.length) {
      val cp = text.codePointAt(i)
      if (cp >= 0xd800 && cp <= 0xdfff) return false
      i += Character.charCount(cp)
    }
    true
  }

  def hostText(text: String): String =
    if (isUnicode(text)) text
    else {
      val result = new java.lang.StringBuilder
      var i = 0
      while (i < text.length) {
        val cp = text.codePointAt(i)
        result.appendCodePoint(if (cp >= 0xd800 && cp <= 0xdfff) 0xfffd else cp)
        i += Character.charCount(cp)
      }
      result.toString
    }

  def pathValue(bytes: Bytes): Value =
    ExternalValue(BytesValue(bytes, 0, bytes.length))

  private def normalizeTempPrefix(prefix: String): String = {
    val base =
      if (prefix.isEmpty) "tmp"
      else prefix
    if (base.length >= 3) base
    else base + ("_" * (3 - base.length))
  }

  private def isValidTempNamePart(part: String): Boolean =
    !part.exists(ch => ch == '/' || ch == '\\' || Character.isISOControl(ch))

  private def instantValueFromNanos(nanos: BigInteger): Value =
    // Struct-1 values are represented as identity in the evaluator.
    VInt(nanos)

  private def durationValueFromNanos(nanos: BigInteger): Value =
    // Struct-1 values are represented as identity in the evaluator.
    VInt(nanos)

  private def fileKindValue(kindTag: Int): Value =
    SumValue(kindTag, UnitValue)

  private def ioerror_other(
      context: String,
      code: Int,
      message: String
  ): Value =
    SumValue(
      IOErrorTagOther,
      ProductValue.fromList(
        Str(hostText(context)) :: VInt(code) :: Str(hostText(message)) :: Nil
      )
    )

  private[bosatsu] def ioerror_from_throwable(
      context: String,
      t: Throwable
  ): Value =
    t match {
      case _: NoSuchFileException =>
        ioerror_known(IOErrorTagNotFound, context)
      case _: AccessDeniedException | _: SecurityException =>
        ioerror_known(IOErrorTagAccessDenied, context)
      case _: FileAlreadyExistsException =>
        ioerror_known(IOErrorTagAlreadyExists, context)
      case _: NotDirectoryException =>
        ioerror_known(IOErrorTagNotDirectory, context)
      case _: DirectoryNotEmptyException =>
        ioerror_known(IOErrorTagNotEmpty, context)
      case _: java.nio.channels.NonReadableChannelException =>
        ioerror_known(IOErrorTagBadFileDescriptor, context)
      case _: java.nio.channels.NonWritableChannelException =>
        ioerror_known(IOErrorTagBadFileDescriptor, context)
      case _: java.nio.channels.ClosedChannelException =>
        ioerror_known(IOErrorTagBadFileDescriptor, context)
      case _: java.io.EOFException =>
        ioerror_known(IOErrorTagBrokenPipe, context)
      case _: java.io.InterruptedIOException =>
        ioerror_known(IOErrorTagInterrupted, context)
      case _: UnsupportedOperationException |
          _: java.nio.file.AtomicMoveNotSupportedException =>
        ioerror_known(IOErrorTagUnsupported, context)
      case _: InvalidPathException =>
        ioerror_invalid_argument(context)
      case _: IllegalArgumentException =>
        ioerror_invalid_argument(context)
      case _: CharacterCodingException =>
        ioerror_invalid_utf8(context)
      case other =>
        ioerror_other(
          context,
          0,
          Option(other.getMessage).getOrElse(other.getClass.getSimpleName)
        )
    }

  private[bosatsu] def ioerror_cross_device_link(context: String): Value =
    ioerror_known(IOErrorTagCrossDeviceLink, context)

  private inline def asJavaPath(
      path: Value,
      inline context: => String
  ): Either[Value, JPath] =
    try {
      path match {
        case ExternalValue(b: BytesValue) if b.len > 0 =>
          Right(JvmPathBytes.toPath(b))
        case _ => Left(ioerror_invalid_argument(context))
      }
    } catch {
      case NonFatal(t) => Left(ioerror_from_throwable(context, t))
    }

  private def asHandleValue(v: Value): Either[Value, HandleValue] =
    v match {
      case ExternalValue(h: HandleValue) => Right(h)
      case _                             =>
        Left(ioerror_invalid_argument("expected Handle"))
    }

  private def asProcessValue(v: Value): Either[Value, ProcessValue] =
    v match {
      case ExternalValue(p: ProcessValue) => Right(p)
      case _                              =>
        Left(ioerror_invalid_argument("expected Process"))
    }

  private[bosatsu] def asBool(v: Value): Either[Value, Boolean] =
    v match {
      case s: SumValue if s.variant == 1 && (s.value == UnitValue) =>
        Right(true)
      case s: SumValue if s.variant == 0 && (s.value == UnitValue) =>
        Right(false)
      case _ =>
        Left(ioerror_invalid_argument("expected Bool"))
    }

  private[bosatsu] def asStringList(v: Value): Either[Value, List[String]] =
    Value.VList.unapply(v) match {
      case None =>
        Left(ioerror_invalid_argument("expected List[String]"))
      case Some(items) =>
        items.foldRight(Right(Nil): Either[Value, List[String]]) { (item, acc) =>
          for {
            tail <- acc
            str <- item match {
              case Str(s) => Right(s)
              case _      =>
                Left(ioerror_invalid_argument("expected List[String]"))
            }
          } yield str :: tail
        }
    }

  private def asString(v: Value, context: String): Either[Value, String] =
    v match {
      case Str(s) => Right(s)
      case _      => Left(ioerror_invalid_argument(context))
    }

  private def asOpenModeTag(v: Value, context: => String): Either[Value, Int] =
    v match {
      case s: SumValue =>
        if ((s.variant >= 0) && (s.variant <= 5)) Right(s.variant)
        else Left(ioerror_invalid_argument(context))
      case _ =>
        Left(ioerror_invalid_argument(context))
    }

  private def asDurationNanos(v: Value): Either[Value, BigInteger] =
    v match {
      case VInt(i)                                 => Right(i)
      case p: ProductValue if p.values.length == 1 =>
        p.get(0) match {
          case VInt(i) => Right(i)
          case _       =>
            Left(ioerror_invalid_argument("invalid Duration value"))
        }
      case _ =>
        Left(ioerror_invalid_argument("invalid Duration value"))
    }

  private def asInt(value: Value, context: String): Either[Value, BigInteger] =
    value match {
      case VInt(i) => Right(i)
      case _       => Left(ioerror_invalid_argument(context))
    }

  // A requested upper bound can be an arbitrary Bosatsu Int. A short
  // read is legal, so never size a host array from the unbounded hint.
  private[bosatsu] val maxReadChunk: BigInteger = BigInteger.valueOf(65536L)

  private def asPositiveIntBounded(
      value: Value,
      context: String
  ): Either[Value, Int] =
    asInt(value, context).flatMap { bi =>
      if (bi.signum <= 0) Left(ioerror_invalid_argument(context))
      else Right(bi.min(maxReadChunk).intValue)
    }

  private def asOptionInt(
      value: Value,
      context: String
  ): Either[Value, Option[BigInteger]] =
    value match {
      case VOption(None)          => Right(None)
      case VOption(Some(VInt(i))) => Right(Some(i))
      case _                      => Left(ioerror_invalid_argument(context))
    }

  private[bosatsu] inline def asOptionJavaPath(
      value: Value,
      inline context: => String
  ): Either[Value, Option[JPath]] =
    value match {
      case VOption(None)            => Right(None)
      case VOption(Some(pathValue)) =>
        asJavaPath(pathValue, context).map(Some(_))
      case _ => Left(ioerror_invalid_argument(context))
    }

  private def openModeName(modeTag: Int): String =
    modeTag match {
      case 0 => "Read"
      case 1 => "WriteExisting"
      case 2 => "ReadWriteExisting"
      case 3 => "AppendExisting"
      case 4 => "AppendOrCreate"
      case 5 => "CreateNew"
      case _ => s"Unknown($modeTag)"
    }

  private def openModePreview(modeValue: Value): String =
    modeValue match {
      case s: SumValue if s.variant >= 0 && s.variant <= 5 =>
        openModeName(s.variant)
      case s: SumValue =>
        s"Unknown(${s.variant})"
      case _ =>
        "<invalid OpenMode>"
    }

  private def stringPreview(value: Value): String =
    value match {
      case Str(s) => s
      case _      => "<invalid String>"
    }

  private def optionalPathPreview(value: Value): String =
    value match {
      case VOption(None) =>
        "<default-temp-dir>"
      case VOption(Some(pathValue)) =>
        asJavaPath(pathValue, "invalid path").fold(
          _ => "<invalid Path>",
          _.toString
        )
      case _ =>
        "<invalid Path option>"
    }

  private def resolvedTempDirPreview(dirOpt: Option[JPath]): String =
    dirOpt match {
      case Some(path) => path.toString
      case None       =>
        Option(System.getProperty("java.io.tmpdir"))
          .getOrElse("<default-temp-dir>")
    }

  private def optionValue(v: Option[Value]): Value =
    v match {
      case Some(value) => VOption.some(value)
      case None        => VOption.none
    }

  // A separate Reader could retain decoded characters invisible to read_bytes
  // and UseHandle. Share one byte cursor, putting back at most the incomplete
  // UTF-8 suffix. Like the C runtime, only block for more if no scalar is ready.
  private def readHandleUtf8(
      input: PushbackInputStream,
      maxChars: Int
  ): Either[Value, Option[String]] =
    try {
      val limit = maxChars.min(8192)
      val bytes = ByteBuffer.allocate(limit + 3)
      val chars = CharBuffer.allocate(bytes.capacity())
      val decoder = StandardCharsets.UTF_8.newDecoder()
      var count = input.read(bytes.array(), 0, limit)
      if (count < 0) Right(None)
      else {
        var more = true
        while (more) {
          val _ = bytes.limit(count)
          val result = decoder.decode(bytes, chars, false)
          if (result.isError) result.throwException()
          if (chars.position() > 0) {
            input.unread(bytes.array(), bytes.position(), bytes.remaining())
            more = false
          } else {
            val next = input.read()
            if (next < 0) throw new CharacterCodingException()
            bytes.array()(count) = next.toByte
            count += 1
          }
        }
        Right(Some(chars.flip().toString))
      }
    } catch {
      case NonFatal(t) =>
        Left(ioerror_from_throwable("reading utf8 from handle", t))
    }

  private def readFromInputStream(
      stream: InputStream,
      maxBytes: Int,
      context: String
  ): Either[Value, Option[BytesValue]] =
    try {
      val buffer = new Array[Byte](maxBytes)
      val count = stream.read(buffer, 0, maxBytes)
      if (count <= 0) Right(None)
      else {
        val bytes =
          if (count == maxBytes) buffer
          else java.util.Arrays.copyOf(buffer, count)
        Right(Some(BytesValue(Bytes.unsafeFromArray(bytes), 0, bytes.length)))
      }
    } catch {
      case NonFatal(t) =>
        Left(ioerror_from_throwable(context, t))
    }

  private def writeToOutputStream(
      output: OutputStream,
      bytes: BytesValue,
      context: String
  ): Either[Value, Unit] =
    try {
      if (bytes.len > 0)
        output.write(bytes.data.unsafeReadOnlyView, bytes.offset, bytes.len)
      Right(())
    } catch {
      case NonFatal(t) =>
        Left(ioerror_from_throwable(context, t))
    }

  private[bosatsu] def prog_effect2(
      a: Value,
      b: Value,
      fn: (Value, Value) => Value
  ): Value =
    prog_effect(
      Value.Tuple(a, b),
      {
        case p: ProductValue if p.values.length == 2 =>
          fn(p.get(0), p.get(1))
        case other =>
          sys.error(s"invalid effect2 payload: $other")
      }
    )

  private[bosatsu] def prog_effect3(
      a: Value,
      b: Value,
      c: Value,
      fn: (Value, Value, Value) => Value
  ): Value =
    prog_effect(
      Value.Tuple(a, b, c),
      {
        case p: ProductValue if p.values.length == 3 =>
          fn(p.get(0), p.get(1), p.get(2))
        case other =>
          sys.error(s"invalid effect3 payload: $other")
      }
    )

  private def bytesValue(bytes: BytesValue): Value =
    if (bytes.len == 0) emptyBytes
    else ExternalValue(bytes)

  private def core_read_bytes_from_handle(
      handle: HandleValue,
      maxBytes: Int
  ): Either[Value, Option[BytesValue]] =
    handle match {
      case HandleStdin =>
        readFromInputStream(stdinBytes, maxBytes, "reading bytes from stdin")
      case f: ChannelHandle if f.readable && f.channel.isOpen =>
        readFromInputStream(f.input, maxBytes, "reading bytes from file")
      case _: DirectoryHandle | _: ChannelHandle =>
        Left(ioerror_known(IOErrorTagBadFileDescriptor, "reading file"))
      case ReaderHandle(_, true) =>
        Left(
          ioerror_known(IOErrorTagBadFileDescriptor, "reading closed handle")
        )
      case ReaderHandle(input, false) =>
        readFromInputStream(input, maxBytes, "reading bytes from handle")
      case HandleStdout | HandleStderr | WriterHandle(_, _) =>
        Left(
          ioerror_known(
            IOErrorTagBadFileDescriptor,
            "reading from write-only handle"
          )
        )
    }

  // Captured output decodes leniently with `new String`, not the strict
  // Bytes.decodeUtf8: writing arbitrary bytes must not fail, so malformed
  // input becomes U+FFFD, as on a real terminal.
  private def core_write_bytes_to_handle(
      handle: HandleValue,
      bytes: BytesValue
  ): Either[Value, Unit] =
    handle match {
      case HandleStdout =>
        currentProgRuntime.value match {
          case Some(runtime) =>
            runtime.stdout.append(
              new String(
                bytes.data.unsafeReadOnlyView,
                bytes.offset,
                bytes.len,
                StandardCharsets.UTF_8
              )
            )
            Right(())
          case None =>
            try {
              if (bytes.len > 0)
                System.out.write(
                  bytes.data.unsafeReadOnlyView,
                  bytes.offset,
                  bytes.len
                )
              Right(())
            } catch {
              case NonFatal(t) =>
                Left(ioerror_from_throwable("writing bytes to stdout", t))
            }
        }
      case HandleStderr =>
        currentProgRuntime.value match {
          case Some(runtime) =>
            runtime.stderr.append(
              new String(
                bytes.data.unsafeReadOnlyView,
                bytes.offset,
                bytes.len,
                StandardCharsets.UTF_8
              )
            )
            Right(())
          case None =>
            try {
              if (bytes.len > 0)
                System.err.write(
                  bytes.data.unsafeReadOnlyView,
                  bytes.offset,
                  bytes.len
                )
              Right(())
            } catch {
              case NonFatal(t) =>
                Left(ioerror_from_throwable("writing bytes to stderr", t))
            }
        }
      case f: ChannelHandle if f.writable && f.channel.isOpen =>
        attempt("writing bytes") {
          writeToOutputStream(f.output, bytes, "writing bytes to file")
        }.flatten
      case _: DirectoryHandle | _: ChannelHandle =>
        Left(ioerror_known(IOErrorTagBadFileDescriptor, "writing file"))
      case WriterHandle(_, true) =>
        Left(
          ioerror_known(IOErrorTagBadFileDescriptor, "writing closed handle")
        )
      case WriterHandle(output, false) =>
        writeToOutputStream(output, bytes, "writing bytes to handle")
      case HandleStdin | ReaderHandle(_, _) =>
        Left(
          ioerror_known(
            IOErrorTagBadFileDescriptor,
            "writing to read-only handle"
          )
        )
    }

  private def core_read_bytes_impl(
      handleValue: Value,
      maxBytesValue: Value
  ): Either[Value, Option[BytesValue]] =
    for {
      handle <- asHandleValue(handleValue)
      maxBytes <- asPositiveIntBounded(
        maxBytesValue,
        "read_bytes max_bytes must be > 0"
      )
      result <- core_read_bytes_from_handle(handle, maxBytes)
    } yield result

  private def core_write_bytes_impl(
      handleValue: Value,
      bytesValue: Value
  ): Either[Value, Unit] =
    for {
      handle <- asHandleValue(handleValue)
      bytes <- bytesValue match {
        case ExternalValue(_: BytesValue) => Right(asBytes(bytesValue))
        case _                            =>
          Left(ioerror_invalid_argument("expected Bytes for write_bytes"))
      }
      _ <- core_write_bytes_to_handle(handle, bytes)
    } yield ()

  private def core_read_all_bytes_impl(
      handleValue: Value,
      chunkSizeValue: Value
  ): Either[Value, BytesValue] =
    for {
      handle <- asHandleValue(handleValue)
      chunkSize <- asPositiveIntBounded(
        chunkSizeValue,
        "read_all_bytes chunk_size must be > 0"
      )
      result <- {
        val out = new ByteArrayOutputStream()
        var done = false
        var err: Option[Value] = None

        while (!done && err.isEmpty) {
          core_read_bytes_from_handle(handle, chunkSize) match {
            case Left(e) =>
              err = Some(e)
            case Right(None) =>
              done = true
            case Right(Some(chunk)) =>
              if (chunk.len > 0)
                out.write(
                  chunk.data.unsafeReadOnlyView,
                  chunk.offset,
                  chunk.len
                )
          }
        }

        err match {
          case Some(e) => Left(e)
          case None    =>
            val data = out.toByteArray
            if (data.isEmpty) Right(EmptyBytesRepr)
            else Right(BytesValue(Bytes.unsafeFromArray(data), 0, data.length))
        }
      }
    } yield result

  private def core_copy_bytes_impl(
      srcValue: Value,
      dstValue: Value,
      chunkSizeValue: Value,
      maxTotalValue: Value
  ): Either[Value, BigInteger] =
    for {
      src <- asHandleValue(srcValue)
      dst <- asHandleValue(dstValue)
      chunkSize <- asPositiveIntBounded(
        chunkSizeValue,
        "copy_bytes chunk_size must be > 0"
      )
      maxTotal <- asOptionInt(
        maxTotalValue,
        "copy_bytes max_total must be Option[Int]"
      )
      _ <- maxTotal match {
        case Some(i) if i.signum < 0 =>
          Left(ioerror_invalid_argument("copy_bytes max_total must be >= 0"))
        case _ => Right(())
      }
      copied <- {
        maxTotal match {
          case Some(i) if i.signum == 0 =>
            Right(BigInteger.ZERO)
          case _ =>
            var done = false
            var total = BigInteger.ZERO
            var err: Option[Value] = None

            while (!done && err.isEmpty) {
              val toRead =
                maxTotal match {
                  case Some(limit) =>
                    val remaining = limit.subtract(total)
                    if (remaining.signum <= 0) {
                      done = true
                      0
                    } else {
                      val maxChunk = BigInteger.valueOf(chunkSize.toLong)
                      if (remaining.compareTo(maxChunk) >= 0) chunkSize
                      else remaining.intValue
                    }
                  case None => chunkSize
                }

              if (!done && toRead > 0) {
                core_read_bytes_from_handle(src, toRead) match {
                  case Left(e) =>
                    err = Some(e)
                  case Right(None) =>
                    done = true
                  case Right(Some(chunk)) =>
                    core_write_bytes_to_handle(dst, chunk) match {
                      case Left(e) =>
                        err = Some(e)
                      case Right(_) =>
                        total = total.add(BigInteger.valueOf(chunk.len.toLong))
                    }
                }
              }
            }

            err match {
              case Some(e) => Left(e)
              case None    => Right(total)
            }
        }
      }
    } yield copied

  private def core_read_utf8_impl(
      handleValue: Value,
      maxCharsValue: Value
  ): Either[Value, Option[String]] =
    for {
      handle <- asHandleValue(handleValue)
      maxCharsBI <- maxCharsValue match {
        case VInt(i) => Right(i)
        case _ => Left(ioerror_invalid_argument("expected Int for max_chars"))
      }
      maxChars <- {
        if (maxCharsBI.signum <= 0)
          Left(ioerror_invalid_argument("read_utf8 max_chars must be > 0"))
        else if (maxCharsBI.compareTo(MaxIntBI) > 0) Right(Int.MaxValue)
        else Right(maxCharsBI.intValue)
      }
      result <- handle match {
        case HandleStdin =>
          readHandleUtf8(stdinBytes, maxChars)
        case f: ChannelHandle if f.readable && f.channel.isOpen =>
          readHandleUtf8(f.input, maxChars)
        case _: DirectoryHandle | _: ChannelHandle =>
          Left(ioerror_known(IOErrorTagBadFileDescriptor, "reading file"))
        case ReaderHandle(input, closed) =>
          if (closed)
            Left(
              ioerror_known(
                IOErrorTagBadFileDescriptor,
                "reading closed handle"
              )
            )
          else readHandleUtf8(input, maxChars)
        case HandleStdout | HandleStderr | WriterHandle(_, _) =>
          Left(
            ioerror_known(
              IOErrorTagBadFileDescriptor,
              "reading from write-only handle"
            )
          )
      }
    } yield result

  private def core_write_utf8_impl(
      handleValue: Value,
      textValue: Value
  ): Either[Value, Unit] =
    for {
      handle <- asHandleValue(handleValue)
      text <- textValue match {
        case Str(s) => Right(s)
        case _      =>
          Left(ioerror_invalid_argument("expected String for write_utf8"))
      }
      _ <- handle match {
        case HandleStdout =>
          currentProgRuntime.value match {
            case Some(runtime) =>
              runtime.stdout.append(text)
              Right(())
            case None =>
              try {
                System.out.print(text)
                Right(())
              } catch {
                case NonFatal(t) =>
                  Left(ioerror_from_throwable("writing to stdout", t))
              }
          }
        case HandleStderr =>
          currentProgRuntime.value match {
            case Some(runtime) =>
              runtime.stderr.append(text)
              Right(())
            case None =>
              try {
                System.err.print(text)
                Right(())
              } catch {
                case NonFatal(t) =>
                  Left(ioerror_from_throwable("writing to stderr", t))
              }
          }
        case f: ChannelHandle if f.writable && f.channel.isOpen =>
          attempt("writing utf8") {
            f.output.write(text.getBytes(StandardCharsets.UTF_8))
          }
        case _: DirectoryHandle | _: ChannelHandle =>
          Left(ioerror_known(IOErrorTagBadFileDescriptor, "writing file"))
        case WriterHandle(output, closed) =>
          if (closed)
            Left(
              ioerror_known(
                IOErrorTagBadFileDescriptor,
                "writing closed handle"
              )
            )
          // Share the pipe buffer with write_bytes so alternating text and
          // binary writes cannot overtake one another before flush.
          else attempt("writing utf8 to handle") {
            output.write(text.getBytes(StandardCharsets.UTF_8))
          }
        case HandleStdin | ReaderHandle(_, _) =>
          Left(
            ioerror_known(
              IOErrorTagBadFileDescriptor,
              "writing to read-only handle"
            )
          )
      }
    } yield ()

  private def core_flush_impl(handleValue: Value): Either[Value, Unit] =
    for {
      handle <- asHandleValue(handleValue)
      _ <- handle match {
        case HandleStdout =>
          currentProgRuntime.value match {
            case Some(_) => Right(())
            case None    =>
              try {
                System.out.flush()
                Right(())
              } catch {
                case NonFatal(t) =>
                  Left(ioerror_from_throwable("flushing stdout", t))
              }
          }
        case HandleStderr =>
          currentProgRuntime.value match {
            case Some(_) => Right(())
            case None    =>
              try {
                System.err.flush()
                Right(())
              } catch {
                case NonFatal(t) =>
                  Left(ioerror_from_throwable("flushing stderr", t))
              }
          }
        case WriterHandle(output, closed) =>
          if (closed)
            Left(
              ioerror_known(
                IOErrorTagBadFileDescriptor,
                "flushing closed handle"
              )
            )
          else attempt("flushing handle")(output.flush())
        case f: ChannelHandle if f.channel.isOpen  => Right(())
        case _: DirectoryHandle | _: ChannelHandle =>
          Left(ioerror_known(IOErrorTagBadFileDescriptor, "flushing file"))
        case HandleStdin | ReaderHandle(_, _) =>
          Right(())
      }
    } yield ()

  private def core_close_impl(handleValue: Value): Either[Value, Unit] =
    for {
      handle <- asHandleValue(handleValue)
      _ <- handle match {
        case HandleStdin | HandleStdout | HandleStderr =>
          Right(())
        case f: ChannelHandle =>
          f.owner.end()
          attempt("closing file")(f.channel.close())
        case d: DirectoryHandle =>
          d.owner.end()
          attempt("closing directory")(closeDirectory(d))
        case rh: ReaderHandle =>
          rh.owner.end()
          attempt("closing handle")(closePipeReader(rh))
        case wh: WriterHandle =>
          wh.owner.end()
          attempt("closing handle")(closePipeWriter(wh))
      }
    } yield ()

  // The host close of each kind of handle a run can own. The close effect
  // and the teardown of the owning run both end here, so a close fails the
  // same way whichever of them attempts it.
  private def closeDirectory(d: DirectoryHandle): Unit =
    if (!d.closed) { d.closed = true; d.stream.close() }

  private def closePipeReader(rh: ReaderHandle): Unit =
    if (!rh.closed) {
      rh.input.close()
      rh.closed = true
    }

  // Closing flushes the bytes the pipe still buffers, which fails once the
  // child has exited. A failed final flush still closes the underlying
  // stream.
  private def closePipeWriter(wh: WriterHandle): Unit =
    if (!wh.closed) {
      wh.closed = true
      wh.output.close()
    }

  // The run that opens a directory owns its handle until a close.
  private def directoryHandle(stream: SecureDirectoryStream[JPath]): Value = {
    val handle = DirectoryHandle(stream, false)
    handle.owner = ProgFibers.ownHandle(() => closeDirectory(handle))
    ExternalValue(handle)
  }

  private def fileKindTag(
      isSymbolicLink: Boolean,
      isRegularFile: Boolean,
      isDirectory: Boolean
  ): Int =
    if (isSymbolicLink) 2
    else if (isRegularFile) 0
    else if (isDirectory) 1
    else 3

  private def instantToNanos(instant: java.time.Instant): BigInteger =
    BigInteger
      .valueOf(instant.getEpochSecond)
      .multiply(OneBillionBI)
      .add(BigInteger.valueOf(instant.getNano.toLong))

  private def fileStatValue(
      kindTag: Int,
      size: Long,
      mtime: FileTime,
      posixModeBits: Option[Int]
  ): Value =
    ProductValue.fromList(
      fileKindValue(kindTag) ::
        VInt(BigInteger.valueOf(size)) ::
        instantValueFromNanos(instantToNanos(mtime.toInstant)) ::
        optionValue(
          posixModeBits.map(bits => VInt(BigInteger.valueOf(bits.toLong)))
        ) :: Nil
    )

  private def basicFileStatValue(attrs: BasicFileAttributes): Value =
    fileStatValue(
      fileKindTag(attrs.isSymbolicLink, attrs.isRegularFile, attrs.isDirectory),
      attrs.size,
      attrs.lastModifiedTime,
      None
    )

  private def unixFileStatValue(
      attrs: java.util.Map[String, AnyRef]
  ): Value = {
    // The provider returns one heterogeneous snapshot. Validate it at
    // the boundary and let stat use its typed fallback on other providers.
    (attrs.get("isSymbolicLink"), attrs.get("isRegularFile"),
      attrs.get("isDirectory"), attrs.get("size"),
      attrs.get("lastModifiedTime"), attrs.get("mode")) match {
      case (link: java.lang.Boolean, regular: java.lang.Boolean,
          directory: java.lang.Boolean, size: java.lang.Long,
          mtime: FileTime, mode: java.lang.Integer) =>
        fileStatValue(
          fileKindTag(link.booleanValue, regular.booleanValue, directory.booleanValue),
          size.longValue,
          mtime,
          Some(mode.intValue & PosixModeMask)
        )
      case _ => throw new UnsupportedOperationException("incomplete Unix file attributes")
    }
  }

  private def posixPermissionsToModeBits(
      permissions: java.util.Set[PosixFilePermission]
  ): Int = {
    val iterator = permissions.iterator()
    var modeBits = 0
    while (iterator.hasNext) {
      val permission = iterator.next().nn
      modeBits =
        modeBits | (if (permission eq PosixFilePermission.OWNER_READ) 256
                    else if (permission eq PosixFilePermission.OWNER_WRITE) 128
                    else if (permission eq PosixFilePermission.OWNER_EXECUTE) 64
                    else if (permission eq PosixFilePermission.GROUP_READ) 32
                    else if (permission eq PosixFilePermission.GROUP_WRITE) 16
                    else if (permission eq PosixFilePermission.GROUP_EXECUTE) 8
                    else if (permission eq PosixFilePermission.OTHERS_READ) 4
                    else if (permission eq PosixFilePermission.OTHERS_WRITE) 2
                    else 1)
    }
    modeBits
  }

  private def modeBitsToPosixPermissions(
      modeBits: Int
  ): java.util.Set[PosixFilePermission] = {
    val permissions = EnumSet.noneOf(classOf[PosixFilePermission])

    def addIf(mask: Int, permission: PosixFilePermission): Unit =
      if ((modeBits & mask) == mask) {
        permissions.add(permission): Unit
      }

    addIf(256, PosixFilePermission.OWNER_READ)
    addIf(128, PosixFilePermission.OWNER_WRITE)
    addIf(64, PosixFilePermission.OWNER_EXECUTE)
    addIf(32, PosixFilePermission.GROUP_READ)
    addIf(16, PosixFilePermission.GROUP_WRITE)
    addIf(8, PosixFilePermission.GROUP_EXECUTE)
    addIf(4, PosixFilePermission.OTHERS_READ)
    addIf(2, PosixFilePermission.OTHERS_WRITE)
    addIf(1, PosixFilePermission.OTHERS_EXECUTE)
    permissions
  }

  private def posixFileStatValue(
      attrs: PosixFileAttributes
  ): Value = {
    val modeBits = posixPermissionsToModeBits(attrs.permissions())
    fileStatValue(
      fileKindTag(attrs.isSymbolicLink, attrs.isRegularFile, attrs.isDirectory),
      attrs.size,
      attrs.lastModifiedTime,
      Some(modeBits)
    )
  }

  private enum StdioMode derives CanEqual {
    case Inherit, Pipe, Null
    case Feed(source: InputStream)
    case Drain(target: OutputStream)
  }

  private def stdioMode(value: Value, index: Int): Either[Value, StdioMode] =
    value match {
      case s: SumValue if s.variant == 0 => Right(StdioMode.Inherit)
      case s: SumValue if s.variant == 1 => Right(StdioMode.Pipe)
      case s: SumValue if s.variant == 2 => Right(StdioMode.Null)
      case s: SumValue if s.variant == 3 =>
        asHandleValue(s.value.get(0)).flatMap {
          case HandleStdin if index == 0 =>
            if (stdinInput.used.get())
              Left(
                ioerror_known(
                  IOErrorTagUnsupported,
                  "cannot borrow previously read stdin"
                )
              )
            else Right(StdioMode.Inherit)
          case HandleStdout if index == 1 => Right(StdioMode.Inherit)
          case HandleStderr if index == 2 => Right(StdioMode.Inherit)
          case HandleStdout if index == 2 => Right(StdioMode.Drain(System.out))
          case HandleStderr if index == 1 => Right(StdioMode.Drain(System.err))
          case f: ChannelHandle if f.channel.isOpen && !f.borrowable =>
            Left(
              ioerror_known(
                IOErrorTagUnsupported,
                "cannot borrow non-seekable handle"
              )
            )
          case f: ChannelHandle
              if f.readable && f.channel.isOpen && index == 0 =>
            Right(StdioMode.Feed(f.input))
          case f: ChannelHandle
              if f.writable && f.channel.isOpen && index != 0 =>
            attempt("preparing process output")(StdioMode.Drain(f.output))
          case ReaderHandle(_, false) if index == 0 =>
            Left(
              ioerror_known(
                IOErrorTagUnsupported,
                "cannot borrow non-file stdin"
              )
            )
          case WriterHandle(_, false) if index != 0 =>
            Left(
              ioerror_known(
                IOErrorTagUnsupported,
                "cannot borrow non-file output"
              )
            )
          case _ =>
            Left(
              ioerror_known(
                IOErrorTagBadFileDescriptor,
                "invalid process stdio handle"
              )
            )
        }
      case _ => Left(ioerror_invalid_argument("invalid Stdio value"))
    }

  private def spawnResultValue(
      processValue: ProcessValue,
      stdinHandle: Option[HandleValue],
      stdoutHandle: Option[HandleValue],
      stderrHandle: Option[HandleValue]
  ): Value =
    ProductValue.fromList(
      ExternalValue(processValue) ::
        optionValue(stdinHandle.map(ExternalValue(_))) ::
        optionValue(stdoutHandle.map(ExternalValue(_))) ::
        optionValue(stderrHandle.map(ExternalValue(_))) :: Nil
    )

  def prog_core_read_utf8(handle: Value, maxChars: Value): Value =
    prog_effect2(
      handle,
      maxChars,
      (h, n) =>
        core_read_utf8_impl(h, n) match {
          case Right(result) =>
            prog_pure(
              optionValue(result.map(Str(_)))
            )
          case Left(err) =>
            prog_raise_error(err)
        }
    )

  def prog_core_write_utf8(handle: Value, text: Value): Value =
    prog_effect2(
      handle,
      text,
      (h, t) =>
        core_write_utf8_impl(h, t) match {
          case Right(_)  => prog_pure(UnitValue)
          case Left(err) => prog_raise_error(err)
        }
    )

  def prog_core_read_bytes(handle: Value, maxBytes: Value): Value =
    prog_effect2(
      handle,
      maxBytes,
      (h, n) =>
        core_read_bytes_impl(h, n) match {
          case Right(result) =>
            prog_pure(optionValue(result.map(bytesValue)))
          case Left(err) =>
            prog_raise_error(err)
        }
    )

  def prog_core_write_bytes(handle: Value, bytes: Value): Value =
    prog_effect2(
      handle,
      bytes,
      (h, b) =>
        core_write_bytes_impl(h, b) match {
          case Right(_)  => prog_pure(UnitValue)
          case Left(err) => prog_raise_error(err)
        }
    )

  def prog_core_read_all_bytes(handle: Value, chunkSize: Value): Value =
    prog_effect2(
      handle,
      chunkSize,
      (h, c) =>
        core_read_all_bytes_impl(h, c) match {
          case Right(result) =>
            prog_pure(bytesValue(result))
          case Left(err) =>
            prog_raise_error(err)
        }
    )

  def prog_core_copy_bytes(
      src: Value,
      dst: Value,
      chunkSize: Value,
      maxTotal: Value
  ): Value =
    prog_effect(
      Value.Tuple(src, dst, chunkSize, maxTotal),
      {
        case p: ProductValue if p.values.length == 4 =>
          core_copy_bytes_impl(p.get(0), p.get(1), p.get(2), p.get(3)) match {
            case Right(count) => prog_pure(VInt(count))
            case Left(err)    => prog_raise_error(err)
          }
        case other =>
          sys.error(s"invalid effect payload for copy_bytes: $other")
      }
    )

  def prog_core_flush(handle: Value): Value =
    prog_effect(
      handle,
      h =>
        core_flush_impl(h) match {
          case Right(_)  => prog_pure(UnitValue)
          case Left(err) => prog_raise_error(err)
        }
    )

  def prog_core_close(handle: Value): Value =
    prog_effect(
      handle,
      h =>
        core_close_impl(h) match {
          case Right(_)  => prog_pure(UnitValue)
          case Left(err) => prog_raise_error(err)
        }
    )

  private def attempt[A](context: String)(run: => A): Either[Value, A] =
    try Right(run)
    catch {
      case _: UnsupportedOperationException =>
        Left(ioerror_known(IOErrorTagUnsupported, context))
      case NonFatal(t) => Left(ioerror_from_throwable(context, t))
    }

  private[bosatsu] def fileEffect(
      context: String
  )(run: => Either[Value, Value]): Value =
    prog_effect(
      UnitValue,
      _ => attempt(context)(run).flatten.fold(prog_raise_error, prog_pure)
    )

  private def directory(
      value: Value
  ): Either[Value, SecureDirectoryStream[JPath]] =
    asHandleValue(value).flatMap {
      case d: DirectoryHandle if !d.closed => Right(d.stream)
      case _: DirectoryHandle              =>
        Left(ioerror_known(IOErrorTagBadFileDescriptor, "closed directory"))
      case f: ChannelHandle if !f.channel.isOpen =>
        Left(ioerror_known(IOErrorTagBadFileDescriptor, "closed file"))
      case _ =>
        Left(ioerror_known(IOErrorTagNotDirectory, "expected directory handle"))
    }

  private def secure(
      stream: DirectoryStream[JPath]
  ): SecureDirectoryStream[JPath] =
    stream match {
      case d: SecureDirectoryStream[JPath] => d
      case other                           =>
        other.close()
        throw new UnsupportedOperationException(
          "secure directory stream required"
        )
    }

  private def withParent[A](
      path: JPath
  )(use: (SecureDirectoryStream[JPath], JPath) => A): A = {
    val abs = path.toAbsolutePath
    val base = Option(abs.getParent).getOrElse(abs)
    val name = Option(abs.getFileName).getOrElse(JPath.of("."))
    val parent = secure(Files.newDirectoryStream(base))
    try use(parent, name)
    finally parent.close()
  }

  def prog_core_open_dir(path: Value): Value =
    fileEffect("open_dir") {
      asJavaPath(path, "open_dir").map(p =>
        withParent(p)((dir, name) =>
          directoryHandle(
            dir.newDirectoryStream(name, LinkOption.NOFOLLOW_LINKS)
          )
        )
      )
    }

  def prog_core_open_dir_at(parent: Value, name: Value): Value =
    fileEffect("open_dir_at") {
      for {
        dir <- directory(parent)
        p <- asJavaPath(name, "open_dir_at")
      } yield directoryHandle(
        dir.newDirectoryStream(p, LinkOption.NOFOLLOW_LINKS)
      )
    }

  def prog_core_list_dir_at(parent: Value): Value =
    fileEffect("list_dir_at") {
      directory(parent).map { d =>
        val stream =
          d.newDirectoryStream(JPath.of("."), LinkOption.NOFOLLOW_LINKS)
        try {
          val names = List.newBuilder[Bytes]
          val it = stream.iterator()
          while (it.hasNext)
            names += JvmPathBytes.fileNameBytes(it.next())
          Value.VList(
            names.result().sortWith(Bytes.bytesInstances.lt).map(pathValue)
          )
        } finally stream.close()
      }
    }

  private type PermissionAttribute = FileAttribute[java.util.Set[PosixFilePermission]]

  private def creationAttrs(
      mode: Value,
      isDir: Boolean
  ): List[PermissionAttribute] = {
    val bits = mode.asSum.variant match {
      case 0 => if (isDir) 448 else 384
      case 1 => return Nil
      case _ =>
        mode.asSum.value.get(0) match {
          case VInt(b) if b.signum >= 0 && b.bitLength <= 9 => b.intValue
          case _                                            =>
            throw new UnsupportedOperationException("special creation bits")
        }
    }
    List(PosixFilePermissions.asFileAttribute(modeBitsToPosixPermissions(bits)))
  }

  private val privateMode = SumValue(0, UnitValue)

  private def channelHandle(
      path: JPath,
      parent: Option[SecureDirectoryStream[JPath]],
      tag: Int,
      attrs: List[PermissionAttribute],
      temporary: Boolean,
      follow: Boolean
  ): Value = {
    val flags = new java.util.HashSet[OpenOption]()
    def add(flag: OpenOption): Unit = { val _ = flags.add(flag) }
    if (!follow) add(LinkOption.NOFOLLOW_LINKS)
    val readable = tag == 0 || tag == 2 || temporary
    if (readable) add(StandardOpenOption.READ)
    if (tag != 0) add(StandardOpenOption.WRITE)
    if (tag == 3 || tag == 4) add(StandardOpenOption.APPEND)
    if (tag == 4) add(StandardOpenOption.CREATE)
    if (tag == 5) add(StandardOpenOption.CREATE_NEW)
    val channel = parent match {
      case Some(d) => d.newByteChannel(path, flags, attrs*)
      case None    => Files.newByteChannel(path, flags, attrs*)
    }
    // Every file a program opens comes from here, temporary files
    // included, and the run owns its handle until a close.
    val handle = new ChannelHandle(channel, readable, tag != 0)
    handle.owner = ProgFibers.ownHandle(() => channel.close())
    ExternalValue(handle)
  }

  private def openChannel(
      parent: Option[SecureDirectoryStream[JPath]],
      path: Value,
      mode: Value,
      follow: Boolean
  ): Either[Value, Value] = {
    val op = if (follow) "open_file_follow" else "open_file"
    for {
      p <- asJavaPath(
        path,
        s"$op(path=<invalid Path>, mode=${openModePreview(mode)}): invalid path"
      )
      tag <- asOpenModeTag(
        mode,
        s"$op(path=$p, mode=<invalid OpenMode>): invalid OpenMode value"
      )
      opened <- attempt(
        s"$op(path=$p, mode=${openModeName(tag)}): opening file failed"
      ) {
        val attrs: List[PermissionAttribute] =
          if (tag >= 4) creationAttrs(mode.asSum.value.get(0), false)
          else Nil
        channelHandle(p, parent, tag, attrs, temporary = false, follow = follow)
      }
    } yield opened
  }

  def prog_core_open_file(path: Value, mode: Value): Value =
    fileEffect("open_file")(openChannel(None, path, mode, follow = false))

  // Ordinary lookup, following a final symlink, for trusted paths.
  def prog_core_open_file_follow(path: Value, mode: Value): Value =
    fileEffect("open_file_follow")(
      openChannel(None, path, mode, follow = true)
    )

  def prog_core_open_at(parent: Value, name: Value, mode: Value): Value =
    fileEffect("open_at")(
      directory(parent).flatMap(d =>
        openChannel(Some(d), name, mode, follow = false)
      )
    )

  private def exclusiveTemp(
      base: JPath,
      prefix: String,
      suffix: String
  ): Value = {
    val attrs = creationAttrs(privateMode, false)
    var attempts = 0
    while (attempts < 128) {
      val name = prefix + java.util.UUID.randomUUID().toString + suffix
      val p = base.resolve(name)
      val encoded = pathValue(JvmPathBytes.fromPath(p))
      try {
        val h = channelHandle(p, None, 5, attrs, temporary = true, follow = false)
        return Value.Tuple(encoded, h)
      } catch { case _: FileAlreadyExistsException => attempts += 1 }
    }
    throw new FileAlreadyExistsException("temporary name collisions")
  }

  def prog_random_bytes(count: Value): Value =
    prog_effect(count, {
      case VInt(n) if n.signum >= 0 && n.bitLength <= 31 =>
        if (n.signum == 0) prog_pure(emptyBytes)
        else
          PredefIoCorePlatform.randomBytes(n.intValue) match {
            case Some(bytes) =>
              prog_pure(bytesValue(BytesValue(bytes, 0, bytes.length)))
            case None =>
              prog_raise_error(ioerror_known(IOErrorTagUnsupported, "random_bytes"))
          }
      case _ => prog_raise_error(ioerror_invalid_argument("random_bytes count"))
    })

  def prog_core_create_dir(path: Value, mode: Value): Value =
    fileEffect("create_dir")(asJavaPath(path, "create_dir").map { p =>
      val _ = Files.createDirectory(p, creationAttrs(mode, true)*)
      UnitValue
    })

  // SecureDirectoryStream has no mkdir operation. Rebuilding the name
  // from a saved path would race with replacement of a parent directory.
  def prog_core_create_dir_at(
      parent: Value,
      @scala.annotation.unused name: Value,
      @scala.annotation.unused mode: Value
  ): Value =
    unsupportedDirectoryOperation(parent, "create_dir_at")

  private[bosatsu] def unsupportedDirectoryOperation(
      parent: Value,
      context: String
  ): Value =
    fileEffect(context) {
      directory(parent).flatMap(_ =>
        Left(ioerror_known(IOErrorTagUnsupported, context))
      )
    }

  private def deleteEntry(
      dir: SecureDirectoryStream[JPath],
      name: JPath,
      isDir: Boolean
  ): Value = {
    if (isDir) dir.deleteDirectory(name) else dir.deleteFile(name)
    UnitValue
  }

  def prog_core_remove(path: Value, isDir: Value): Value =
    fileEffect("remove") {
      for {
        p <- asJavaPath(path, "remove"); flag <- asBool(isDir)
      } yield withParent(p)((dir, name) => deleteEntry(dir, name, flag))
    }

  def prog_core_remove_at(parent: Value, name: Value, isDir: Value): Value =
    fileEffect("remove_at") {
      for {
        d <- directory(parent); p <- asJavaPath(name, "remove_at");
        flag <- asBool(isDir)
      } yield deleteEntry(d, p, flag)
    }

  def prog_core_rename(from: Value, to: Value, mode: Value): Value =
    fileEffect("rename") {
      if (mode.asSum.variant == 0)
        Left(ioerror_known(IOErrorTagUnsupported, "exclusive rename"))
      else
        for {
          a <- asJavaPath(from, "rename"); b <- asJavaPath(to, "rename")
        } yield {
          val _ = Files.move(a, b, StandardCopyOption.ATOMIC_MOVE)
          UnitValue
        }
    }

  def prog_core_rename_at(
      srcDir: Value,
      srcName: Value,
      dstDir: Value,
      dstName: Value,
      mode: Value
  ): Value =
    fileEffect("rename_at") {
      for {
        a <- directory(srcDir)
        b <- directory(dstDir)
        src <- asJavaPath(srcName, "rename_at")
        dst <- asJavaPath(dstName, "rename_at")
        _ <-
          if (mode.asSum.variant == 0)
            Left(ioerror_known(IOErrorTagUnsupported, "exclusive rename"))
          else Right(a.move(src, b, dst))
      } yield UnitValue
    }

  private def dirAttributes(
      d: SecureDirectoryStream[JPath]
  ): BasicFileAttributes =
    d.getFileAttributeView(classOf[BasicFileAttributeView]).readAttributes()

  def prog_core_canonicalize(path: Value): Value =
    fileEffect("canonicalize") {
      asJavaPath(path, "canonicalize").map { p =>
        // Path drops trailing slashes, and on macOS toRealPath can
        // discard a non-directory before "..". Require the original
        // lookup to succeed before accepting a canonical spelling.
        val bytes = asBytes(path)
        val trailing = bytes.data(bytes.offset + bytes.len - 1) == 47
        if (trailing || System.getProperty("os.name") == "Mac OS X") {
          val attrs = Files.readAttributes(p, classOf[BasicFileAttributes])
          if (trailing && !attrs.isDirectory)
            throw new NotDirectoryException(p.toString)
        }
        pathValue(JvmPathBytes.fromPath(p.toRealPath()))
      }
    }

  def prog_core_create_hard_link_at(srcDir: Value, dstDir: Value): Value =
    fileEffect("create_hard_link_at") {
      directory(srcDir)
        .flatMap(_ => directory(dstDir))
        .flatMap(_ => Left(ioerror_known(IOErrorTagUnsupported, "create_hard_link_at")))
    }

  def prog_core_stat_at(parent: Value, name: Value): Value =
    fileEffect("stat_at") {
      for { d <- directory(parent); p <- asJavaPath(name, "stat_at") } yield {
        try {
          val view = d.getFileAttributeView(
            p,
            classOf[PosixFileAttributeView],
            LinkOption.NOFOLLOW_LINKS
          )
          val attrs =
            if (view eq null)
              basicFileStatValue(
                d.getFileAttributeView(
                  p,
                  classOf[BasicFileAttributeView],
                  LinkOption.NOFOLLOW_LINKS
                ).readAttributes()
              )
            else posixFileStatValue(view.readAttributes())
          optionValue(Some(attrs))
        } catch { case _: NoSuchFileException => optionValue(None) }
      }
    }

  private def onResource(h: Value, op: String)(
      run: HandleValue => Value
  ): Value =
    fileEffect(op)(asHandleValue(h).flatMap {
      case d: DirectoryHandle if d.closed =>
        Left(ioerror_known(IOErrorTagBadFileDescriptor, op))
      case f: ChannelHandle if !f.channel.isOpen =>
        Left(ioerror_known(IOErrorTagBadFileDescriptor, op))
      case handle => Right(run(handle))
    })

  // Java NIO exposes attributes of an open directory but no equivalent
  // for a FileChannel. Never re-resolve a saved name to emulate fstat.
  def prog_core_stat_handle(h: Value): Value = onResource(h, "stat_handle") {
    case d: DirectoryHandle =>
      val v = d.stream.getFileAttributeView(classOf[PosixFileAttributeView])
      if (v eq null) basicFileStatValue(dirAttributes(d.stream))
      else posixFileStatValue(v.readAttributes())
    case _ => throw new UnsupportedOperationException
  }

  // Bosatsu/IO/Terminal on the JVM, which cannot ask about one descriptor.
  // What it knows about a handle without asking:
  sealed private trait TerminalHandle derives CanEqual
  private object TerminalHandle {
    // A file, a pipe to a child or a directory, after its close.
    case object Closed extends TerminalHandle
    // A pipe to a child, a directory, or a standard handle of a run that
    // reads a string and hands its output back as strings.
    case object NotTerminal extends TerminalHandle
    // The stdin or the stdout of this process. They share one fact: the
    // JVM's console is a terminal only when both of them are.
    case object Console extends TerminalHandle
    // The stderr of this process, or a file, which may have been opened on
    // a terminal device.
    case object Unknown extends TerminalHandle
  }

  private def terminalHandle(h: Value): Either[Value, TerminalHandle] =
    asHandleValue(h).map {
      case DirectoryHandle(_, closed) =>
        if (closed) TerminalHandle.Closed else TerminalHandle.NotTerminal
      case ReaderHandle(_, closed) =>
        if (closed) TerminalHandle.Closed else TerminalHandle.NotTerminal
      case WriterHandle(_, closed) =>
        if (closed) TerminalHandle.Closed else TerminalHandle.NotTerminal
      case f: ChannelHandle =>
        if (f.channel.isOpen) TerminalHandle.Unknown else TerminalHandle.Closed
      case HandleStdin | HandleStdout | HandleStderr if !runtimeHostStdio =>
        TerminalHandle.NotTerminal
      case HandleStdin | HandleStdout => TerminalHandle.Console
      case HandleStderr               => TerminalHandle.Unknown
    }

  // consoleIsTerminal is asked only about the stdin or stdout of this
  // process. When it answers false one of the two is redirected, and
  // nothing says which, so that is Unsupported and not False.
  def prog_core_is_terminal(h: Value, consoleIsTerminal: () => Boolean): Value =
    fileEffect("is_terminal") {
      terminalHandle(h).flatMap {
        case TerminalHandle.NotTerminal => Right(bool(false))
        case TerminalHandle.Console if consoleIsTerminal() => Right(bool(true))
        case TerminalHandle.Console | TerminalHandle.Unknown =>
          Left(ioerror_known(IOErrorTagUnsupported, "is_terminal"))
        case TerminalHandle.Closed =>
          Left(ioerror_known(IOErrorTagBadFileDescriptor, "is_terminal"))
      }
    }

  // The JDK has no call for the size of a terminal, so only a handle that
  // is known not to be one has an answer.
  def prog_core_terminal_size(h: Value): Value =
    fileEffect("terminal_size") {
      terminalHandle(h).flatMap {
        case TerminalHandle.NotTerminal => Right(optionValue(None))
        case TerminalHandle.Console | TerminalHandle.Unknown =>
          Left(ioerror_known(IOErrorTagUnsupported, "terminal_size"))
        case TerminalHandle.Closed =>
          Left(ioerror_known(IOErrorTagBadFileDescriptor, "terminal_size"))
      }
    }

  def prog_core_same_file(left: Value, right: Value): Value =
    fileEffect("same_file") {
      def key(h: Value): Either[Value, Object] = asHandleValue(h).flatMap {
        case d: DirectoryHandle if !d.closed =>
          Option(dirAttributes(d.stream).fileKey())
            .toRight(ioerror_known(IOErrorTagUnsupported, "file identity"))
        case _: DirectoryHandle =>
          Left(ioerror_known(IOErrorTagBadFileDescriptor, "same_file"))
        case f: ChannelHandle if !f.channel.isOpen =>
          Left(ioerror_known(IOErrorTagBadFileDescriptor, "same_file"))
        case _ => Left(ioerror_known(IOErrorTagUnsupported, "same_file"))
      }
      for { a <- key(left); b <- key(right) } yield bool(a.equals(b))
    }

  def prog_core_set_mode(h: Value, mode: Value): Value =
    onResource(h, "set_mode") {
      case d: DirectoryHandle =>
        val v = d.stream.getFileAttributeView(classOf[PosixFileAttributeView])
        if (v eq null) throw new UnsupportedOperationException
        mode match {
          case VInt(b) if b.signum >= 0 && b.bitLength <= 9 =>
            v.setPermissions(modeBitsToPosixPermissions(b.intValue))
          case _ => throw new UnsupportedOperationException
        }
        UnitValue
      case _ => throw new UnsupportedOperationException
    }

  private def setMtime(view: BasicFileAttributeView, mtime: Value): Value = {
    // UnixSecureDirectoryStream passes signed microseconds to futimes.
    // Check before FileTime.to can silently saturate at a Long boundary.
    val time = mtime match {
      case VInt(ns) if ns.divide(BigInteger.valueOf(1000L)).bitLength <= 63 =>
        val parts = ns.divideAndRemainder(OneBillionBI)
        FileTime.from(Instant.ofEpochSecond(parts(0).longValue, parts(1).longValue))
      case _ => throw new IllegalArgumentException("unrepresentable mtime")
    }
    view.setTimes(time, null, null)
    UnitValue
  }

  def prog_core_set_mtime(h: Value, mtime: Value): Value =
    onResource(h, "set_mtime") {
      case d: DirectoryHandle =>
        setMtime(d.stream.getFileAttributeView(classOf[BasicFileAttributeView]), mtime)
      case _ => throw new UnsupportedOperationException
    }

  def prog_core_set_mtime_at(parent: Value, name: Value, mtime: Value): Value =
    fileEffect("set_mtime_at") {
      for {
        d <- directory(parent)
        p <- asJavaPath(name, "set_mtime_at")
      } yield {
        val view = d.getFileAttributeView(
          p,
          classOf[BasicFileAttributeView],
          LinkOption.NOFOLLOW_LINKS
        )
        // The Unix JDK opens the child read-only to set times. It cannot
        // open a symlink this way and can block opening a FIFO. Keep
        // NOFOLLOW_LINKS on the view to protect against a later link swap.
        val attrs = view.readAttributes()
        if (!attrs.isRegularFile && !attrs.isDirectory)
          throw new UnsupportedOperationException
        setMtime(view, mtime)
      }
    }

  private def filePosition(h: Value, n: Value, truncating: Boolean): Value =
    onResource(h, if (truncating) "truncate" else "seek") {
      case f: ChannelHandle =>
        n match {
          case VInt(b) if b.signum >= 0 && b.bitLength <= 63 =>
            val pos = b.longValue
            if (truncating) {
              if (!f.writable)
                throw new java.nio.channels.NonWritableChannelException()
              val old = f.logicalPosition
              if (pos > f.channel.size())
                throw new UnsupportedOperationException
              val _ = f.channel.truncate(pos)
              f.seek(old)
            } else f.seek(pos)
            UnitValue
          case _ => throw new IllegalArgumentException
        }
      case _ => throw new UnsupportedOperationException
    }

  def prog_core_seek(h: Value, n: Value): Value = filePosition(h, n, false)
  def prog_core_truncate(h: Value, n: Value): Value = filePosition(h, n, true)
  def prog_core_sync(h: Value): Value = onResource(h, "sync") {
    case f: ChannelHandle =>
      f.channel match {
        case file: FileChannel => file.force(true); UnitValue
        case _                 => throw new UnsupportedOperationException
      }
    case _ => throw new UnsupportedOperationException
  }

  def prog_core_create_temp_file(
      dir: Value,
      prefix: Value,
      suffix: Value
  ): Value =
    prog_effect3(
      dir,
      prefix,
      suffix,
      (dirValue, prefixValue, suffixValue) => {
        val prefixPreview = stringPreview(prefixValue)
        val suffixPreview = stringPreview(suffixValue)
        val dirPreview = optionalPathPreview(dirValue)
        val result = for {
          dirOpt <- asOptionJavaPath(
            dirValue,
            s"create_temp_file(dir=<invalid Path option>, prefix=$prefixPreview, suffix=$suffixPreview): invalid temp file dir"
          )
          rawPrefix <- asString(
            prefixValue,
            s"create_temp_file(dir=$dirPreview, prefix=<invalid String>, suffix=$suffixPreview): invalid temp file prefix"
          )
          rawSuffix <- asString(
            suffixValue,
            s"create_temp_file(dir=$dirPreview, prefix=$rawPrefix, suffix=<invalid String>): invalid temp file suffix"
          )
          callContext =
            s"create_temp_file(dir=${resolvedTempDirPreview(dirOpt)}, prefix=$rawPrefix, suffix=$rawSuffix)"
          _ <-
            if (isValidTempNamePart(rawPrefix)) Right(())
            else
              Left(
                ioerror_invalid_argument(
                  s"$callContext: invalid temp file prefix"
                )
              )
          _ <-
            if (isValidTempNamePart(rawSuffix)) Right(())
            else
              Left(
                ioerror_invalid_argument(
                  s"$callContext: invalid temp file suffix"
                )
              )
          tempFile <- attempt(s"$callContext: creating temp file failed") {
            val base =
              dirOpt.getOrElse(JPath.of(System.getProperty("java.io.tmpdir")))
            exclusiveTemp(base, normalizeTempPrefix(rawPrefix), rawSuffix)
          }
        } yield tempFile

        result match {
          case Right(tempFile) => prog_pure(tempFile)
          case Left(err)       => prog_raise_error(err)
        }
      }
    )

  def prog_core_create_temp_dir(
      dir: Value,
      prefix: Value
  ): Value =
    prog_effect2(
      dir,
      prefix,
      (dirValue, prefixValue) => {
        val prefixPreview = stringPreview(prefixValue)
        val dirPreview = optionalPathPreview(dirValue)
        val result = for {
          dirOpt <- asOptionJavaPath(
            dirValue,
            s"create_temp_dir(dir=<invalid Path option>, prefix=$prefixPreview): invalid temp dir"
          )
          rawPrefix <- asString(
            prefixValue,
            s"create_temp_dir(dir=$dirPreview, prefix=<invalid String>): invalid temp dir prefix"
          )
          callContext =
            s"create_temp_dir(dir=${resolvedTempDirPreview(dirOpt)}, prefix=$rawPrefix)"
          _ <-
            if (isValidTempNamePart(rawPrefix)) Right(())
            else
              Left(
                ioerror_invalid_argument(
                  s"$callContext: invalid temp dir prefix"
                )
              )
          tempPath <- {
            try {
              val created =
                dirOpt match {
                  case Some(base) =>
                    Files.createTempDirectory(
                      base,
                      normalizeTempPrefix(rawPrefix),
                      creationAttrs(privateMode, true)*
                    )
                  case None =>
                    Files.createTempDirectory(
                      normalizeTempPrefix(rawPrefix),
                      creationAttrs(privateMode, true)*
                    )
                }
              Right(created)
            } catch {
              case NonFatal(t) =>
                Left(
                  ioerror_from_throwable(
                    s"$callContext: Files.createTempDirectory failed",
                    t
                  )
                )
            }
          }
          pathOut <-
            try Right(pathValue(JvmPathBytes.fromPath(tempPath)))
            catch {
              case NonFatal(t) =>
                try { val _ = Files.deleteIfExists(tempPath) }
                catch { case NonFatal(_) => () }
                Left(ioerror_from_throwable(callContext, t))
            }
        } yield pathOut

        result match {
          case Right(pathOut) => prog_pure(pathOut)
          case Left(err)      => prog_raise_error(err)
        }
      }
    )

  def prog_core_list_dir(path: Value): Value =
    prog_effect(
      path,
      pathValue => {
        val result = for {
          javaPath <- asJavaPath(pathValue, "invalid path for list_dir")
          children <- {
            try {
              val stream = Files.list(javaPath)
              try {
                val iterator = stream.iterator()
                val base = asBytes(pathValue)
                val builder = List.newBuilder[Bytes]
                while (iterator.hasNext)
                  builder += JvmPathBytes.child(base, iterator.next())
                Right(
                  builder
                    .result()
                    .sortWith(Bytes.bytesInstances.lt)
                    .map(PredefImpl.pathValue)
                )
              } finally {
                stream.close()
              }
            } catch {
              case NonFatal(t) =>
                Left(ioerror_from_throwable("list_dir", t))
            }
          }
        } yield Value.VList(children)

        result match {
          case Right(paths) => prog_pure(paths)
          case Left(err)    => prog_raise_error(err)
        }
      }
    )

  def prog_core_stat(path: Value): Value =
    prog_effect(
      path,
      pathValue => {
        val result = for {
          javaPath <- asJavaPath(pathValue, "invalid path for stat")
          statValue <- attempt("stat") {
            try {
              val st =
                try
                  unixFileStatValue(
                    Files.readAttributes(
                      javaPath,
                      UnixStatAttributeView,
                      LinkOption.NOFOLLOW_LINKS
                    )
                  )
                catch {
                  case _: UnsupportedOperationException =>
                    try
                      posixFileStatValue(
                        Files.readAttributes(
                          javaPath,
                          classOf[PosixFileAttributes],
                          LinkOption.NOFOLLOW_LINKS
                        )
                      )
                    catch {
                      case _: UnsupportedOperationException =>
                        basicFileStatValue(
                          Files.readAttributes(
                            javaPath,
                            classOf[BasicFileAttributes],
                            LinkOption.NOFOLLOW_LINKS
                          )
                        )
                    }
                }
              Some(st)
            } catch { case _: NoSuchFileException => None }
          }
        } yield optionValue(statValue)

        result match {
          case Right(v)  => prog_pure(v)
          case Left(err) => prog_raise_error(err)
        }
      }
    )

  def prog_core_get_env(name: Value): Value =
    prog_effect(
      name,
      n =>
        n match {
          case Str(s) =>
            Option(System.getenv(s)) match {
              case Some(text) if !isUnicode(text) =>
                prog_raise_error(ioerror_invalid_utf8("reading environment"))
              case value => prog_pure(optionValue(value.map(Str(_))))
            }
          case _      =>
            prog_raise_error(ioerror_invalid_argument("get_env expects String"))
        }
    )

  private[bosatsu] def startProcess(
      builder: ProcessBuilder,
      stdio: Value,
      start: (ProcessBuilder, Boolean) => (JProcess, OutputStream)
  ): Either[Value, Value] = stdio match {
    case Value.Tuple(List(in, out, err)) =>
      for {
        input <- stdioMode(in, 0)
        output <- stdioMode(out, 1)
        error <- stdioMode(err, 2)
        result <- {
          def redirect(mode: StdioMode): Redirect = mode match {
            case StdioMode.Inherit => Redirect.INHERIT
            case StdioMode.Null    => Redirect.DISCARD
            case _                 => Redirect.PIPE
          }
          // DISCARD is output-only. A closed writer supplies immediate EOF.
          val _ = builder.redirectInput(input match {
            case StdioMode.Inherit => Redirect.INHERIT
            case _                 => Redirect.PIPE
          })
          val _ = builder.redirectOutput(redirect(output))
          val _ = builder.redirectError(redirect(error))
          val (process, stream) = start(builder, input match {
            case StdioMode.Feed(_) => true
            case _                 => false
          })
          val copies = List.newBuilder[FutureTask[Unit]]
          def bridge(copy: => Unit): Unit = {
            val task = new FutureTask[Unit](() => copy)
            val thread = new Thread(task, "bosatsu-stdio")
            thread.setDaemon(true)
            copies += task
            thread.start()
          }

          def reader(mode: StdioMode, stream: InputStream): Option[ReaderHandle] =
            mode match {
              case StdioMode.Pipe =>
                Some(ReaderHandle(
                  new PushbackInputStream(stream, 3),
                  closed = false
                ))
              case StdioMode.Drain(target) =>
                bridge {
                  try {
                    // Stop at the direct child's exit, including any bytes
                    // already waiting. A descendant may keep the pipe open.
                    val buf = new Array[Byte](16384)
                    def drainAvailable(): Boolean = {
                      var left = stream.available()
                      val hadData = left > 0
                      while (left > 0) {
                        val n = stream.read(buf, 0, left.min(buf.length))
                        if (n <= 0) left = 0
                        else {
                          target.write(buf, 0, n)
                          left -= n
                        }
                      }
                      hadData
                    }
                    while (process.isAlive) {
                      if (!drainAvailable()) {
                        val _ = process.waitFor(5, TimeUnit.MILLISECONDS)
                      }
                    }
                    val _ = drainAvailable()
                    target.flush()
                  } finally stream.close()
                }
                None
              case _ => None
            }

          try {
            val stdout = reader(output, process.getInputStream)
            val stderr = reader(error, process.getErrorStream)
            val stdin: Option[WriterHandle] = input match {
              case StdioMode.Pipe =>
                // Keep pending writes in our buffer. A descendant might still
                // hold the read end after wait, so never flush to an exited child.
                val pipe = new BufferedOutputStream(new OutputStream {
                  override def write(b: Int): Unit = write(Array(b.toByte), 0, 1)
                  override def write(buf: Array[Byte], off: Int, len: Int): Unit = {
                    if (!process.isAlive) throw new EOFException("child exited")
                    stream.write(buf, off, len)
                    stream.flush()
                  }
                  override def close(): Unit = stream.close()
                })
                Some(WriterHandle(pipe, closed = false))
              case StdioMode.Feed(source) =>
                bridge {
                  // A child is free to ignore or close its borrowed stdin.
                  // Only errors reading the caller's file are copy failures.
                  try {
                    val buf = new Array[Byte](16384)
                    var feeding = process.isAlive
                    while (feeding) {
                      val n = source.read(buf)
                      if (n < 0) feeding = false
                      else
                        try stream.write(buf, 0, n)
                        catch { case _: IOException => feeding = false }
                    }
                  } finally stream.close()
                }
                None
              case StdioMode.Null =>
                stream.close()
                None
              case _ => None
            }
            // The launch succeeded, so the run owns the child and each pipe
            // end until the program collects or closes it.
            val child = ProcessValue(process, copies.result())
            child.owner =
              ProgFibers.ownChild(() => child.killNow(), () => child.reap())
            stdin.foreach(end =>
              end.owner = ProgFibers.ownHandle(() => closePipeWriter(end))
            )
            (stdout.toList ::: stderr.toList).foreach(end =>
              end.owner = ProgFibers.ownHandle(() => closePipeReader(end))
            )
            Right(spawnResultValue(child, stdin, stdout, stderr))
          } catch {
            case NonFatal(t) =>
              val _ = process.toHandle.destroyForcibly()
              val _ = process.waitFor()
              Left(ioerror_from_throwable("redirecting process", t))
          }
        }
      } yield result
    case _ => Left(ioerror_invalid_argument("invalid StdioConfig"))
  }

  // wait, wait_timeout and poll collect an exit status. The run stops
  // owning a child once it is settled, whatever the operation reports: a
  // wait that fails on a copy task has still seen the child exit.
  private def collecting[A](child: ProcessValue)(
      status: Either[Value, A]
  ): Either[Value, A] = {
    if (child.settled) child.owner.end()
    status
  }

  def prog_core_wait(process: Value): Value =
    prog_effect(
      process,
      p => {
        val result = for {
          procValue <- asProcessValue(p)
          exitCode <- collecting(procValue)(procValue.waitForExitCode())
        } yield exitCode

        result match {
          case Right(code) => prog_pure(VInt(code))
          case Left(err)   => prog_raise_error(err)
        }
      }
    )

  private val stopSentValue: Value = SumValue(0, UnitValue)
  private val alreadyExitedValue: Value = SumValue(1, UnitValue)

  private def progStopProcess(process: Value, force: Boolean): Value =
    prog_effect(
      process,
      p => {
        val result = for {
          procValue <- asProcessValue(p)
          stopSent <- procValue.stopProcess(force)
        } yield if (stopSent) stopSentValue else alreadyExitedValue

        result match {
          case Right(value) => prog_pure(value)
          case Left(err)    => prog_raise_error(err)
        }
      }
    )

  def prog_core_terminate(process: Value): Value =
    progStopProcess(process, force = false)

  def prog_core_kill(process: Value): Value =
    progStopProcess(process, force = true)

  def prog_core_poll(process: Value): Value =
    prog_effect(
      process,
      p => {
        val result = for {
          procValue <- asProcessValue(p)
          code <- collecting(procValue)(procValue.pollExitCode())
        } yield code

        result match {
          case Right(Some(code)) => prog_pure(VOption.some(VInt(code)))
          case Right(None)       => prog_pure(VOption.none)
          case Left(err)         => prog_raise_error(err)
        }
      }
    )

  def prog_core_wait_timeout(process: Value, duration: Value): Value =
    prog_effect2(
      process,
      duration,
      (p, d) => {
        val result = for {
          procValue <- asProcessValue(p)
          nanos <- asDurationNanos(d)
          code <- collecting(procValue)(procValue.waitForExitCodeTimeout(nanos))
        } yield code

        result match {
          case Right(Some(code)) => prog_pure(VOption.some(VInt(code)))
          case Right(None)       => prog_pure(VOption.none)
          case Left(err)         => prog_raise_error(err)
        }
      }
    )

  private def nowWallEpochNanos(): BigInteger = {
    val instant = java.time.Instant.now()
    BigInteger
      .valueOf(instant.getEpochSecond)
      .multiply(OneBillionBI)
      .add(BigInteger.valueOf(instant.getNano.toLong))
  }

  val prog_core_now_wall: Value =
    prog_effect(UnitValue, _ => prog_pure(instantValueFromNanos(nowWallEpochNanos())))

  val prog_core_now_mono: Value =
    prog_effect(
      UnitValue,
      _ => prog_pure(durationValueFromNanos(BigInteger.valueOf(System.nanoTime())))
    )

  def prog_core_sleep(duration: Value): Value =
    asDurationNanos(duration) match {
      case Right(nanos) =>
        ProgFibers.sleep(nanos, PredefIoCorePlatform.blockingSleep)
      case Left(_) =>
        sys.error("invalid Duration passed to sleep")
    }

  private def run_prog(prog: Value): Either[Value, Value] =
    ProgFibers.run(prog)

  private def runProgWithRuntime(
      prog: Value,
      runtime: ProgRuntimeState
  ): ProgRunResult = {
    val result = currentProgRuntime.withValue(Some(runtime)) {
      run_prog(prog)
    }
    ProgRunResult(result, runtime.stdout.toString, runtime.stderr.toString)
  }

  def runProg(
      prog: Value,
      stdin: String = ""
  ): ProgRunResult = {
    val runtime =
      ProgRuntimeState(
        input = Some(new ProgramInput(
          new ByteArrayInputStream(stdin.getBytes(StandardCharsets.UTF_8))
        )),
        stdout = new StringBuilder,
        stderr = new StringBuilder,
        hostStdio = false
      )

    runProgWithRuntime(prog, runtime)
  }

  private def runProgWithSystemStdin(
      prog: Value
  ): ProgRunResult = {
    val runtime =
      ProgRuntimeState(
        input = Option(System.in).map(new ProgramInput(_)),
        stdout = new StringBuilder,
        stderr = new StringBuilder,
        hostStdio = true
      )

    runProgWithRuntime(prog, runtime)
  }

  private def unwrapSingleFieldStruct(value: Value): Value =
    value match {
      case p: ProductValue if p.values.nonEmpty => unwrapSingleFieldStruct(
          p.get(0)
        )
      case other                                => other
    }

  private def runProgFnWithArgs(value: Value, args: List[String]): Value = {
    val argList = VList(args.map(s => Str(hostText(s))))
    unwrapSingleFieldStruct(value) match {
      case fn: FnValue => callFn1(fn, argList)
      case other       => other
    }
  }

  val EvalRunArgv0: String = "bosatsu-eval"

  def evalRunArgs(args: List[String]): List[String] =
    EvalRunArgv0 :: args

  def runProgMain(
      main: Value,
      args: List[String],
      stdin: String = ""
  ): ProgRunResult = {
    val prog = runProgFnWithArgs(main, args)
    runProg(prog, stdin)
  }

  def runProgMainWithSystemStdin(
      main: Value,
      args: List[String]
  ): ProgRunResult = {
    val prog = runProgFnWithArgs(main, args)
    runProgWithSystemStdin(prog)
  }

  def runProgTest(
      progTest: Value,
      args: List[String]
  ): Either[Value, Value] = {
    val prog = runProgFnWithArgs(progTest, args)
    runProg(prog).result
  }

  // Bosatsu Int shifts: shift_left_Int(a, n) is a * 2^n for n >= 0 and
  // a / 2^-n rounded toward negative infinity for n < 0, and
  // shift_right_Int(a, n) is shift_left_Int(a, -n). The count is an Int, so
  // never truncate it to a JVM Int. Shifting 0, and every right shift, has a
  // value whatever the count. A left shift of a nonzero value by n needs
  // about n bits; a JVM BigInteger holds at most Int.MaxValue bits, so a
  // larger result throws ArithmeticException (as BigInteger itself does for
  // counts just under that), and one too large for the heap runs out of
  // memory, like building any value that is too large.
  final def shiftRight(a: BigInteger, b: BigInteger): BigInteger =
    if (b.signum >= 0) shiftRightBy(a, b) else shiftLeftBy(a, b.negate())

  def shift_right_Int(a: Value, b: Value): Value =
    VInt(shiftRight(i(a), i(b)))

  final def shiftLeft(a: BigInteger, b: BigInteger): BigInteger =
    if (b.signum >= 0) shiftLeftBy(a, b) else shiftRightBy(a, b.negate())

  // a shifted left by n >= 0 bits
  private def shiftLeftBy(a: BigInteger, n: BigInteger): BigInteger =
    if ((a.signum == 0) || (n.signum == 0)) a
    else if (n.compareTo(MaxIntBI) <= 0) a.shiftLeft(n.intValue())
    else
      throw new ArithmeticException(
        s"shift_left_Int: shifting a nonzero Int left by $n bits needs more than ${Int.MaxValue} bits"
      )

  // a shifted right by n >= 0 bits: every bit of a is gone once n reaches
  // a.bitLength, leaving the sign
  private def shiftRightBy(a: BigInteger, n: BigInteger): BigInteger =
    if (n.compareTo(BigInteger.valueOf(a.bitLength.toLong)) >= 0) {
      if (a.signum < 0) BigInteger.ONE.negate() else BigInteger.ZERO
    } else a.shiftRight(n.intValue())

  def shift_left_Int(a: Value, b: Value): Value =
    VInt(shiftLeft(i(a), i(b)))

  def and_Int(a: Value, b: Value): Value =
    ExternalValue(andInt(intRaw(a), intRaw(b)))

  def or_Int(a: Value, b: Value): Value =
    ExternalValue(orInt(intRaw(a), intRaw(b)))

  def xor_Int(a: Value, b: Value): Value =
    ExternalValue(xorInt(intRaw(a), intRaw(b)))

  def not_Int(a: Value): Value =
    ExternalValue(notInt(intRaw(a)))

  def popcount_Int(a: Value): Value =
    VInt(intRaw(a).popCount)

  private def inRangeInt64Index(idx: Long, len: Int): Option[Int] =
    if (idx < 0L || idx >= len.toLong) None else Some(idx.toInt)

  /** The offset and length of `[start, end)` within a view of `len` items,
    * or None when the slice is empty. A negative start counts as zero and
    * an end past `len` counts as `len`. A negative end, or a start after
    * the end, gives an empty slice. Array and Bytes share this contract.
    */
  private def sliceRange(len: Int, start: Long, end: Long): Option[(Int, Int)] = {
    val start1 = if (start < 0L) 0L else start
    val end1 = if (end > len.toLong) len.toLong else end
    // Now 0 <= start1 and end1 <= len, so a nonempty range fits in Int.
    if (start1 < end1) Some((start1.toInt, (end1 - start1).toInt))
    else None
  }

  private val MaxArrayLength: Long = Int.MaxValue.toLong

  /** Narrow the length of a result that is about to be allocated. A length
    * this runtime cannot represent fails like running out of memory, which
    * is how an over-long String fails (see `Bytes.hexLength`). Returning an
    * empty value instead would silently drop the caller's data.
    */
  private def checkedLength(operation: String, length: Long): Int =
    if (length > MaxArrayLength)
      throw new OutOfMemoryError(
        s"$operation: length $length exceeds supported max ($MaxArrayLength)"
      )
    else length.toInt

  private def copyView(arr: ArrayValue): Array[Value] =
    java.util.Arrays.copyOfRange(arr.data, arr.offset, arr.offset + arr.len)

  def int_List_to_Bytes(items: Value): Value = {
    var current = items
    var count = 0

    while (current != VList.VNil) {
      current match {
        case VList.Cons(_, tail) =>
          count = count + 1
          current = tail
        case other =>
          // $COVERAGE-OFF$
          sys.error(s"type error: expected list, found $other")
        // $COVERAGE-ON$
      }
    }

    if (count <= 0) emptyBytes
    else {
      val data = new Array[Byte](count)
      current = items
      var idx = 0

      while (current != VList.VNil) {
        current match {
          case VList.Cons(head, tail) =>
            data(idx) = normalizeByte(intRaw(head))
            idx = idx + 1
            current = tail
          case other =>
            // $COVERAGE-OFF$
            sys.error(s"type error: expected list, found $other")
          // $COVERAGE-ON$
        }
      }

      ExternalValue(BytesValue(Bytes.unsafeFromArray(data), 0, count))
    }
  }

  def int_Array_to_Bytes(array: Value): Value = {
    val arr = asArray(array)
    if (arr.len <= 0) emptyBytes
    else {
      val data = new Array[Byte](arr.len)
      var idx = 0
      while (idx < arr.len) {
        data(idx) = normalizeByte(intRaw(arr.data(arr.offset + idx)))
        idx = idx + 1
      }
      ExternalValue(BytesValue(Bytes.unsafeFromArray(data), 0, arr.len))
    }
  }

  def bytes_to_Int_List(bytesValue: Value): Value = {
    val bytes = asBytes(bytesValue)
    var idx = bytes.len - 1
    var res: Value = VList.VNil
    while (idx >= 0) {
      res = VList.Cons(byteToIntValue(bytes.data(bytes.offset + idx)), res)
      idx = idx - 1
    }
    res
  }

  def bytes_to_Int_Array(bytesValue: Value): Value = {
    val bytes = asBytes(bytesValue)
    if (bytes.len <= 0) emptyArray
    else {
      val data = new Array[Value](bytes.len)
      var idx = 0
      while (idx < bytes.len) {
        data(idx) = byteToIntValue(bytes.data(bytes.offset + idx))
        idx = idx + 1
      }
      ExternalValue(ArrayValue(data, 0, bytes.len))
    }
  }

  def cmp_Bytes(left: Value, right: Value): Value = {
    val a = asBytes(left)
    val b = asBytes(right)
    Value.Comparison.fromInt(
      Bytes.compareSlices(a.data, a.offset, a.len, b.data, b.offset, b.len)
    )
  }

  def tabulate_Bytes(size: Value, fn: Value): Value = {
    val size64 = asInt64(size)
    if (size64 <= 0L) emptyBytes
    else {
      val sz = checkedLength("tabulate_Bytes", size64)
      val data = new Array[Byte](sz)
      val fnT = fn.asFn
      var idx = 0
      while (idx < sz) {
        // Narrowing keeps the low eight bits, like int_List_to_Bytes.
        data(idx) = asInt64(fnT(NonEmptyList(vi64(idx.toLong), Nil))).toByte
        idx = idx + 1
      }
      ExternalValue(BytesValue(Bytes.unsafeFromArray(data), 0, sz))
    }
  }

  def length_Bytes(bytesValue: Value): Value =
    vi64(asBytes(bytesValue).len.toLong)

  def bytes_to_hex_String(bytesValue: Value): Value = {
    val bytes = asBytes(bytesValue)
    Value.Str(Bytes.hexSlice(
      bytes.data, bytes.offset, bytes.len, PredefIoCorePlatform.maxStringLength
    ))
  }

  def get_map_Bytes(
      bytesValue: Value,
      index: Value,
      default: Value,
      fn: Value
  ): Value = {
    val bytes = asBytes(bytesValue)
    inRangeInt64Index(asInt64(index), bytes.len) match {
      case Some(idx) =>
        fn.asFn(
          NonEmptyList(byteToInt64Value(bytes.data(bytes.offset + idx)), Nil)
        )
      case None =>
        default.asFn(NonEmptyList(index, Nil))
    }
  }

  def get_or_Bytes(bytesValue: Value, index: Value, default: Value): Value =
    get_map_Bytes(bytesValue, index, default, FnValue.identity)

  /** The `width` bytes that start at `index`, read as one unsigned number
    * with the first byte the most significant when `bigEndian` and the least
    * significant otherwise, or None if the bytes are not all in range.
    * `width` is 4 or 8. Eight bytes fill the Long, so the last byte read
    * into the top can make it negative.
    */
  private def readFixedBytes(
      bytesValue: Value,
      index: Value,
      width: Int,
      bigEndian: Boolean
  ): Option[Long] = {
    val bytes = asBytes(bytesValue)
    val idx = asInt64(index)
    // len - width is negative for a Bytes shorter than width, so no idx
    // passes, and no sum here can overflow.
    if (idx >= 0L && idx <= (bytes.len - width).toLong) {
      val start = bytes.offset + idx.toInt
      var acc = 0L
      var read = 0
      while (read < width) {
        // Read from the most significant byte down.
        val at = if (bigEndian) read else width - 1 - read
        acc = (acc << 8) | (bytes.data(start + at).toLong & 0xffL)
        read = read + 1
      }
      Some(acc)
    } else None
  }

  // Four bytes are 0 through 0xffffffff, so a caller marks a miss with a
  // default outside that range.
  private def getFixed32OrBytes(
      bytesValue: Value,
      index: Value,
      default: Value,
      bigEndian: Boolean
  ): Value =
    readFixedBytes(bytesValue, index, 4, bigEndian) match {
      case Some(number) => vi64(number)
      case None         => default
    }

  // Eight bytes can be any Int64, so a miss is not a number: it is the
  // result of default(index), and a hit is fn of the number.
  private def getFixed64MapBytes(
      bytesValue: Value,
      index: Value,
      default: Value,
      fn: Value,
      bigEndian: Boolean
  ): Value =
    readFixedBytes(bytesValue, index, 8, bigEndian) match {
      case Some(bits) => fn.asFn(NonEmptyList(vi64(bits), Nil))
      case None       => default.asFn(NonEmptyList(index, Nil))
    }

  def get_le32_or_Bytes(bytesValue: Value, index: Value, default: Value): Value =
    getFixed32OrBytes(bytesValue, index, default, bigEndian = false)

  def get_be32_or_Bytes(bytesValue: Value, index: Value, default: Value): Value =
    getFixed32OrBytes(bytesValue, index, default, bigEndian = true)

  def get_le64_map_Bytes(
      bytesValue: Value,
      index: Value,
      default: Value,
      fn: Value
  ): Value =
    getFixed64MapBytes(bytesValue, index, default, fn, bigEndian = false)

  def get_be64_map_Bytes(
      bytesValue: Value,
      index: Value,
      default: Value,
      fn: Value
  ): Value =
    getFixed64MapBytes(bytesValue, index, default, fn, bigEndian = true)

  def foldl_Bytes(bytesValue: Value, init: Value, fn: Value): Value = {
    val bytes = asBytes(bytesValue)
    val fnT = fn.asFn
    var idx = 0
    var acc = init
    while (idx < bytes.len) {
      acc = fnT(
        NonEmptyList(
          acc,
          byteToInt64Value(bytes.data(bytes.offset + idx)) :: Nil
        )
      )
      idx = idx + 1
    }
    acc
  }

  def foldr_Bytes(bytesValue: Value, fn: Value, init: Value): Value = {
    val bytes = asBytes(bytesValue)
    val fnT = fn.asFn
    var idx = bytes.len - 1
    var acc = init
    while (idx >= 0) {
      acc = fnT(
        NonEmptyList(
          byteToInt64Value(bytes.data(bytes.offset + idx)),
          acc :: Nil
        )
      )
      idx = idx - 1
    }
    acc
  }

  def concat_all_Bytes(chunks: Value): Value = {
    val parts = List.newBuilder[BytesValue]
    var total = 0L
    var current = chunks

    while (current != VList.VNil) {
      current match {
        case VList.Cons(head, tail) =>
          val bytes = asBytes(head)
          parts += bytes
          total = total + bytes.len.toLong
          current = tail
        case other =>
          // $COVERAGE-OFF$
          sys.error(s"type error: expected list, found $other")
        // $COVERAGE-ON$
      }
    }

    if (total <= 0L) emptyBytes
    else {
      val totalInt = checkedLength("concat_all_Bytes", total)
      val data = new Array[Byte](totalInt)
      var offset = 0
      parts.result().iterator.foreach { bytes =>
        if (bytes.len > 0) {
          java.lang.System.arraycopy(
            bytes.data.unsafeReadOnlyView,
            bytes.offset,
            data,
            offset,
            bytes.len
          )
          offset = offset + bytes.len
        }
      }
      ExternalValue(BytesValue(Bytes.unsafeFromArray(data), 0, totalInt))
    }
  }

  def slice_Bytes(bytesValue: Value, start: Value, end: Value): Value = {
    val bytes = asBytes(bytesValue)
    sliceRange(bytes.len, asInt64(start), asInt64(end)) match {
      case Some((from, len)) =>
        ExternalValue(BytesValue(bytes.data, bytes.offset + from, len))
      case None => emptyBytes
    }
  }

  def starts_with_Bytes(bytesValue: Value, prefixValue: Value): Value = {
    val bytes = asBytes(bytesValue)
    val prefix = asBytes(prefixValue)
    if (prefix.len > bytes.len) False
    else {
      var idx = 0
      var equal = true
      while (idx < prefix.len && equal) {
        if (bytes.data(bytes.offset + idx) != prefix.data(prefix.offset + idx))
          equal = false
        idx = idx + 1
      }
      bool(equal)
    }
  }

  def ends_with_Bytes(bytesValue: Value, suffixValue: Value): Value = {
    val bytes = asBytes(bytesValue)
    val suffix = asBytes(suffixValue)
    if (suffix.len > bytes.len) False
    else {
      val start = bytes.len - suffix.len
      var idx = 0
      var equal = true
      while (idx < suffix.len && equal) {
        if (
          bytes.data(bytes.offset + start + idx) != suffix.data(
            suffix.offset + idx
          )
        ) equal = false
        idx = idx + 1
      }
      bool(equal)
    }
  }

  def index_of_Bytes(bytesValue: Value, needleValue: Value, start: Value): Value = {
    val bytes = asBytes(bytesValue)
    val needle = asBytes(needleValue)
    val startRaw = asInt64(start)
    val startIdx =
      if (startRaw < 0L) 0
      else if (startRaw > bytes.len.toLong) bytes.len
      else startRaw.toInt

    if (needle.len == 0) VOption.some(vi64(startIdx.toLong))
    else {
      val maxStart = bytes.len - needle.len
      if (startIdx > maxStart) VOption.none
      else {
        var idx = startIdx
        var found = -1
        while (idx <= maxStart && found < 0) {
          var subIdx = 0
          var matches = true
          while (subIdx < needle.len && matches) {
            if (
              bytes.data(bytes.offset + idx + subIdx) != needle.data(
                needle.offset + subIdx
              )
            ) matches = false
            subIdx = subIdx + 1
          }
          if (matches) found = idx
          else idx = idx + 1
        }
        if (found < 0) VOption.none else VOption.some(vi64(found.toLong))
      }
    }
  }

  def string_to_utf8_Bytes(strValue: Value): Value =
    strValue match {
      case Value.Str(str) =>
        val utf8 = Bytes.fromUTF8String(str)
        if (utf8.length == 0) emptyBytes
        else ExternalValue(BytesValue(utf8, 0, utf8.length))
      case other =>
        // $COVERAGE-OFF$
        sys.error(s"type error: $other")
      // $COVERAGE-ON$
    }

  def utf8_Bytes_to_String(bytesValue: Value): Value = {
    val bytes = asBytes(bytesValue)
    bytes.data.decodeUtf8Slice(bytes.offset, bytes.len) match {
      case Right(str) => VOption.some(Value.Str(str))
      case Left(_)    => VOption.none
    }
  }

  def utf8_Char_at(bytesValue: Value, index: Value): Value = {
    val bytes = asBytes(bytesValue)
    inRangeInt64Index(asInt64(index), bytes.len) match {
      case Some(idx) =>
        utf8CharAt(bytes, idx) match {
          case Some(char) => VOption.some(Value.Str(char))
          case None       => VOption.none
        }
      case None      =>
        VOption.none
    }
  }

  // These private failure paths are reached before narrowing a length or
  // allocating storage. Never silently drop a range or a protobuf field.
  def oversized_range(size: Value): Value =
    throw new OutOfMemoryError(
      s"range_Array: length ${i(size)} exceeds supported max ($MaxArrayLength)"
    )

  def oversized_payload(size: Value, limit: Value): Value =
    throw new IllegalArgumentException(
      s"field_length_delimited: length ${asInt64(size)} exceeds supported max (${asInt64(limit)})"
    )

  def tabulate_Array(size: Value, fn: Value): Value = {
    val size64 = asInt64(size)
    if (size64 <= 0L) emptyArray
    else {
      val sz = checkedLength("tabulate_Array", size64)
      val data = new Array[Value](sz)
      val fnT = fn.asFn
      var idx = 0
      while (idx < sz) {
        data(idx) = fnT(NonEmptyList(vi64(idx.toLong), Nil))
        idx = idx + 1
      }
      ExternalValue(ArrayValue(data, 0, sz))
    }
  }

  def list_to_Array(items: Value): Value = {
    val bldr = List.newBuilder[Value]

    @annotation.tailrec
    def loop(rem: Value): Unit =
      rem match {
        case VList.VNil           => ()
        case VList.Cons(head, t1) =>
          bldr += head
          loop(t1)
        case other =>
          // $COVERAGE-OFF$
          sys.error(s"type error: expected list, found $other")
        // $COVERAGE-ON$
      }

    loop(items)
    val arr = bldr.result().toArray
    if (arr.isEmpty) emptyArray
    else ExternalValue(ArrayValue(arr, 0, arr.length))
  }

  def array_to_List(array: Value): Value = {
    val arr = asArray(array)
    var idx = arr.len - 1
    var res: Value = VList.VNil
    while (idx >= 0) {
      res = VList.Cons(arr.data(arr.offset + idx), res)
      idx = idx - 1
    }
    res
  }

  def length_Array(array: Value): Value =
    vi64(asArray(array).len.toLong)

  def get_map_Array(
      array: Value,
      index: Value,
      default: Value,
      fn: Value
  ): Value = {
    val arr = asArray(array)
    inRangeInt64Index(asInt64(index), arr.len) match {
      case Some(idx) => fn.asFn(NonEmptyList(arr.data(arr.offset + idx), Nil))
      case None      => default.asFn(NonEmptyList(index, Nil))
    }
  }

  def get_or_Array(array: Value, index: Value, default: Value): Value =
    {
      val arr = asArray(array)
      val idx = asInt64(index)
      if (idx >= 0L && idx < arr.len.toLong) arr.data(arr.offset + idx.toInt)
      else default.asFn(NonEmptyList(index, Nil))
    }

  def foldl_with_index_Array(array: Value, init: Value, fn: Value): Value = {
    val arr = asArray(array)
    val fnT = fn.asFn
    var idx = 0
    var acc = init
    // Public indices are relative to the visible slice, never the backing offset.
    while (idx < arr.len) {
      acc = fnT(
        NonEmptyList(acc, arr.data(arr.offset + idx) :: vi64(idx.toLong) :: Nil)
      )
      idx = idx + 1
    }
    acc
  }

  def foldl_Array(array: Value, init: Value, fn: Value): Value = {
    val arr = asArray(array)
    val fnT = fn.asFn
    var idx = 0
    var acc = init
    while (idx < arr.len) {
      acc = fnT(NonEmptyList(acc, arr.data(arr.offset + idx) :: Nil))
      idx = idx + 1
    }
    acc
  }

  def foldr_Array(array: Value, fn: Value, init: Value): Value = {
    val arr = asArray(array)
    val fnT = fn.asFn
    var idx = arr.len - 1
    var acc = init
    while (idx >= 0) {
      acc = fnT(NonEmptyList(arr.data(arr.offset + idx), acc :: Nil))
      idx = idx - 1
    }
    acc
  }

  def map_Array(array: Value, fn: Value): Value = {
    val arr = asArray(array)
    if (arr.len == 0) emptyArray
    else {
      val fnT = fn.asFn
      val mapped = new Array[Value](arr.len)
      var idx = 0
      while (idx < arr.len) {
        mapped(idx) = fnT(NonEmptyList(arr.data(arr.offset + idx), Nil))
        idx = idx + 1
      }
      ExternalValue(ArrayValue(mapped, 0, arr.len))
    }
  }

  def map_with_index_Array(array: Value, fn: Value): Value = {
    val arr = asArray(array)
    if (arr.len == 0) emptyArray
    else {
      val fnT = fn.asFn
      val mapped = new Array[Value](arr.len)
      var idx = 0
      while (idx < arr.len) {
        mapped(idx) = fnT(
          NonEmptyList(arr.data(arr.offset + idx), vi64(idx.toLong) :: Nil)
        )
        idx = idx + 1
      }
      ExternalValue(ArrayValue(mapped, 0, arr.len))
    }
  }

  def filter_Array(array: Value, fn: Value): Value = {
    val arr = asArray(array)
    val len = arr.len

    if (len == 0) emptyArray
    else {
      val fnT = fn.asFn
      var idx = 0

      while (
        idx < len &&
        (fnT(NonEmptyList(arr.data(arr.offset + idx), Nil)) == True)
      ) {
        idx = idx + 1
      }

      if (idx >= len) array
      else {
        val filtered = new Array[Value](len)
        if (idx > 0) {
          java.lang.System.arraycopy(arr.data, arr.offset, filtered, 0, idx)
        }

        var out = idx
        idx = idx + 1
        while (idx < len) {
          val item = arr.data(arr.offset + idx)
          if (fnT(NonEmptyList(item, Nil)) == True) {
            filtered(out) = item
            out = out + 1
          }
          idx = idx + 1
        }

        if (out == 0) emptyArray
        else if (out == filtered.length) ExternalValue(ArrayValue(filtered, 0, out))
        else {
          val trimmed = java.util.Arrays.copyOf(filtered, out)
          ExternalValue(ArrayValue(trimmed, 0, out))
        }
      }
    }
  }

  def flat_map_Array(array: Value, fn: Value): Value = {
    val arr = asArray(array)
    if (arr.len == 0) emptyArray
    else {
      val fnT = fn.asFn
      val mapped = new Array[ArrayValue](arr.len)
      var idx = 0
      var total = 0L
      while (idx < arr.len) {
        val item = arr.data(arr.offset + idx)
        val itemArray = asArray(fnT(NonEmptyList(item, Nil)))
        mapped(idx) = itemArray
        total = total + itemArray.len.toLong
        idx = idx + 1
      }

      if (total <= 0L) emptyArray
      else {
        val totalInt = checkedLength("flat_map_Array", total)
        val data = new Array[Value](totalInt)
        var write = 0
        idx = 0
        while (idx < mapped.length) {
          val itemArray = mapped(idx)
          if (itemArray.len > 0) {
            java.lang.System.arraycopy(
              itemArray.data,
              itemArray.offset,
              data,
              write,
              itemArray.len
            )
            write = write + itemArray.len
          }
          idx = idx + 1
        }
        ExternalValue(ArrayValue(data, 0, totalInt))
      }
    }
  }

  def zip_map_Array(left: Value, right: Value, fn: Value): Value = {
    val leftArr = asArray(left)
    val rightArr = asArray(right)
    val pairLen = math.min(leftArr.len, rightArr.len)
    if (pairLen == 0) emptyArray
    else {
      val fnT = fn.asFn
      val mapped = new Array[Value](pairLen)
      var idx = 0
      while (idx < pairLen) {
        mapped(idx) = fnT(
          NonEmptyList(
            leftArr.data(leftArr.offset + idx),
            rightArr.data(rightArr.offset + idx) :: Nil
          )
        )
        idx = idx + 1
      }
      ExternalValue(ArrayValue(mapped, 0, pairLen))
    }
  }

  def zip_foldl_Array(
      left: Value,
      right: Value,
      init: Value,
      fn: Value
  ): Value = {
    val leftArr = asArray(left)
    val rightArr = asArray(right)
    val pairLen = math.min(leftArr.len, rightArr.len)
    val fnT = fn.asFn
    var idx = 0
    var acc = init
    while (idx < pairLen) {
      acc = fnT(
        NonEmptyList(
          acc,
          leftArr.data(leftArr.offset + idx) ::
            rightArr.data(rightArr.offset + idx) ::
            Nil
        )
      )
      idx = idx + 1
    }
    acc
  }

  def zip_sumf_Array(left: Value, right: Value, fn: Value): Value = {
    val leftArr = asArray(left)
    val rightArr = asArray(right)
    val pairLen = math.min(leftArr.len, rightArr.len)
    if (pairLen <= 0) vf(0.0)
    else {
      val fnT = fn.asFn
      // Seed from the first visible pair so left-to-right reductions preserve
      // sign-sensitive values like -0.0 instead of forcing an initial +0.0.
      var acc = d(
        fnT(
          NonEmptyList(
            leftArr.data(leftArr.offset),
            rightArr.data(rightArr.offset) :: Nil
          )
        )
      )
      var idx = 1
      while (idx < pairLen) {
        val v =
          fnT(
            NonEmptyList(
              leftArr.data(leftArr.offset + idx),
              rightArr.data(rightArr.offset + idx) :: Nil
            )
          )
        acc = acc + d(v)
        idx = idx + 1
      }
      vf(acc)
    }
  }

  def sumf_Array(array: Value): Value = {
    val arr = asArray(array)
    if (arr.len <= 0) vf(0.0)
    else {
      var acc = d(arr.data(arr.offset))
      var idx = 1
      while (idx < arr.len) {
        acc = acc + d(arr.data(arr.offset + idx))
        idx = idx + 1
      }
      vf(acc)
    }
  }

  def sumsqf_Array(array: Value): Value = {
    val arr = asArray(array)
    if (arr.len <= 0) vf(0.0)
    else {
      val first = d(arr.data(arr.offset))
      var acc = first * first
      var idx = 1
      while (idx < arr.len) {
        val item = d(arr.data(arr.offset + idx))
        acc = acc + (item * item)
        idx = idx + 1
      }
      vf(acc)
    }
  }

  def dotf_Array(left: Value, right: Value): Value = {
    val leftArr = asArray(left)
    val rightArr = asArray(right)
    val pairLen = math.min(leftArr.len, rightArr.len)
    if (pairLen <= 0) vf(0.0)
    else {
      var acc =
        d(leftArr.data(leftArr.offset)) * d(rightArr.data(rightArr.offset))
      var idx = 1
      while (idx < pairLen) {
        acc =
          acc + (d(leftArr.data(leftArr.offset + idx)) * d(
            rightArr.data(rightArr.offset + idx)
          ))
        idx = idx + 1
      }
      vf(acc)
    }
  }

  def set_or_self_Array(array: Value, index: Value, value: Value): Value = {
    val arr = asArray(array)
    inRangeInt64Index(asInt64(index), arr.len) match {
      case Some(idx) =>
        val copied = copyView(arr)
        copied(idx) = value
        ExternalValue(ArrayValue(copied, 0, copied.length))
      case None =>
        array
    }
  }

  // Copy the view with `value` placed before index `at`, for 0 <= at <= len.
  // `operation` names the caller if the result is too long to represent.
  private def insertAt(
      operation: String,
      arr: ArrayValue,
      at: Int,
      value: Value
  ): Value = {
    val len1 = checkedLength(operation, arr.len.toLong + 1L)
    val copied = new Array[Value](len1)
    java.lang.System.arraycopy(arr.data, arr.offset, copied, 0, at)
    copied(at) = value
    java.lang.System.arraycopy(
      arr.data,
      arr.offset + at,
      copied,
      at + 1,
      arr.len - at
    )
    ExternalValue(ArrayValue(copied, 0, len1))
  }

  def insert_or_self_Array(array: Value, index: Value, value: Value): Value = {
    val arr = asArray(array)
    val idx = asInt64(index)
    // An insert at `len` appends, so its range is one wider than a get's.
    if (idx < 0L || idx > arr.len.toLong) array
    else insertAt("insert_or_self_Array", arr, idx.toInt, value)
  }

  def remove_or_self_Array(array: Value, index: Value): Value = {
    val arr = asArray(array)
    inRangeInt64Index(asInt64(index), arr.len) match {
      case Some(at) =>
        if (arr.len == 1) emptyArray
        else {
          val copied = new Array[Value](arr.len - 1)
          java.lang.System.arraycopy(arr.data, arr.offset, copied, 0, at)
          java.lang.System.arraycopy(
            arr.data,
            arr.offset + at + 1,
            copied,
            at,
            arr.len - at - 1
          )
          ExternalValue(ArrayValue(copied, 0, copied.length))
        }
      case None =>
        array
    }
  }

  def append_Array(array: Value, value: Value): Value = {
    val arr = asArray(array)
    insertAt("append_Array", arr, arr.len, value)
  }

  def sort_Array(array: Value, cmpFn: Value): Value = {
    val arr = asArray(array)
    if (arr.len < 2) array
    else {
      val data = copyView(arr)
      val cmp = cmpFn.asFn
      java.util.Arrays.sort(
        data.asInstanceOf[Array[AnyRef]],
        new java.util.Comparator[AnyRef] {
          def compare(left: AnyRef, right: AnyRef): Int = {
            val res = cmp(
              NonEmptyList(
                left.asInstanceOf[Value],
                right.asInstanceOf[Value] :: Nil
              )
            ).asSum.variant
            if (res < 1) -1 else if (res > 1) 1 else 0
          }
        }
      )
      ExternalValue(ArrayValue(data, 0, data.length))
    }
  }

  def concat_all_Array(arrays: Value): Value = {
    val as = List.newBuilder[ArrayValue]
    var current = arrays
    var total = 0L

    while (current != VList.VNil) {
      current match {
        case VList.Cons(head, tail) =>
          val arr = asArray(head)
          as += arr
          total = total + arr.len.toLong
          current = tail
        case other =>
          // $COVERAGE-OFF$
          sys.error(s"type error: expected list, found $other")
        // $COVERAGE-ON$
      }
    }

    if (total <= 0L) emptyArray
    else {
      val totalInt = checkedLength("concat_all_Array", total)
      val data = new Array[Value](totalInt)
      var offset = 0
      as.result().iterator.foreach { arr =>
        if (arr.len > 0) {
          java.lang.System.arraycopy(
            arr.data,
            arr.offset,
            data,
            offset,
            arr.len
          )
          offset = offset + arr.len
        }
      }
      ExternalValue(ArrayValue(data, 0, totalInt))
    }
  }

  def slice_Array(array: Value, start: Value, end: Value): Value = {
    val arr = asArray(array)
    sliceRange(arr.len, asInt64(start), asInt64(end)) match {
      case Some((from, len)) =>
        ExternalValue(ArrayValue(arr.data, arr.offset + from, len))
      case None => emptyArray
    }
  }

  final def int_to_String(intValue: Value): Value =
    Value.Str(intRaw(intValue).show)

  final def string_to_Int(strValue: Value): Value = {
    val str = strValue match {
      case Value.Str(s) => s
      case other        => sys.error(s"type error: $other")
    }
    parseDecimalInt(str) match {
      case Some(bi) => Value.VOption.some(VInt(bi))
      case None     => Value.VOption.none
    }
  }

  // string_to_Int accepts an optional '-' and then one or more ASCII digits,
  // the same rule as the C runtime and the generated Python. BigInteger alone
  // also takes a leading '+' and the digits of other scripts, such as
  // Arabic-Indic or fullwidth digits.
  private[bosatsu] def parseDecimalInt(str: String): Option[BigInteger] = {
    val start = if (str.startsWith("-")) 1 else 0
    var idx = start
    while ((idx < str.length) && {
        val c = str.charAt(idx)
        ('0' <= c) && (c <= '9')
      }) idx += 1
    if ((idx == str.length) && (idx > start)) Some(new BigInteger(str))
    else None
  }

  def trace(prefix: Value, v: Value): Value = {
    val prestr = prefix match {
      case Value.Str(s) => s
      case other        => sys.error(s"type error: $other")
    }
    println(s"$prestr: $v")
    v
  }

  def cmp_String(a: Value, b: Value): Value =
    (a, b) match {
      case (Value.Str(sa), Value.Str(sb)) =>
        Value.Comparison.fromInt(StringUtil.codePointCompare(sa, sb))
      case other => sys.error(s"type error: $other")
    }

  // we represent chars as single code-point strings
  def char_to_String(item: Value): Value = item

  private val maxUnicodeScalarValue = BigInteger.valueOf(0x10ffffL)
  private val highSurrogateStart = BigInteger.valueOf(0xd800L)
  private val highSurrogateEnd = BigInteger.valueOf(0xdfffL)

  def char_to_Int(item: Value): Value =
    item match {
      case Value.Str(s) =>
        Value.VInt(BigInteger.valueOf(s.codePointAt(0).toLong))
      case other =>
        // $COVERAGE-OFF$
        sys.error(s"type error: $other")
      // $COVERAGE-ON$
    }

  def cmp_Char(a: Value, b: Value): Value =
    (a, b) match {
      case (Value.Str(sa), Value.Str(sb)) =>
        Value.Comparison.fromInt(
          java.lang.Integer.compare(sa.codePointAt(0), sb.codePointAt(0))
        )
      case other =>
        // $COVERAGE-OFF$
        sys.error(s"type error: $other")
      // $COVERAGE-ON$
    }

  def eq_Char(a: Value, b: Value): Value =
    (a, b) match {
      case (Value.Str(sa), Value.Str(sb)) =>
        bool(sa == sb)
      case other =>
        // $COVERAGE-OFF$
        sys.error(s"type error: $other")
      // $COVERAGE-ON$
    }

  def int_to_Char(item: Value): Value = {
    val codePoint = i(item)
    val isInRange =
      codePoint.signum >= 0 && codePoint.compareTo(maxUnicodeScalarValue) <= 0
    val isSurrogate =
      codePoint.compareTo(highSurrogateStart) >= 0 &&
        codePoint.compareTo(highSurrogateEnd) <= 0

    if (!isInRange || isSurrogate) Value.VOption.none
    else {
      val cp = codePoint.intValue()
      Value.VOption.some(Value.Str(new String(Character.toChars(cp))))
    }
  }

  def char_List_to_String(chars: Value): Value =
    concat_String(chars)

  def concat_String(items: Value): Value =
    items match {
      case Value.VList(parts) =>
        Value.Str(parts.iterator.map {
          case Value.Str(s) => s
          case other        =>
            // $COVERAGE-OFF$
            sys.error(s"type error: $other")
          // $COVERAGE-ON$
        }.mkString)

      case other =>
        // $COVERAGE-OFF$
        sys.error(s"type error: $other")
      // $COVERAGE-ON$
    }

  // return an Option[(String, String)]
  def partitionString(arg: Value, sep: Value): Value = {
    val sepS = sep.asExternal.toAny.asInstanceOf[String]

    if (sepS.isEmpty) Value.VOption.none
    else {
      val argS = arg.asExternal.toAny.asInstanceOf[String]

      val idx = argS.indexOf(sepS)
      if (idx < 0) Value.VOption.none
      else
        Value.VOption.some {
          val left = argS.substring(0, idx)
          val right = argS.substring(idx + sepS.length)
          Value.Tuple(Value.ExternalValue(left), Value.ExternalValue(right))
        }
    }
  }

  def rightPartitionString(arg: Value, sep: Value): Value = {
    val sepS = sep.asExternal.toAny.asInstanceOf[String]

    if (sepS.isEmpty) Value.VOption.none
    else {
      val argS = arg.asExternal.toAny.asInstanceOf[String]
      val idx = argS.lastIndexOf(sepS)
      if (idx < 0) Value.VOption.none
      else
        Value.VOption.some {
          val left = argS.substring(0, idx)
          val right = argS.substring(idx + sepS.length)
          Value.Tuple(Value.ExternalValue(left), Value.ExternalValue(right))
        }
    }
  }

  // return an Option[(String, String)] with a single-codepoint head and the remaining tail
  def uncons_String(arg: Value): Value = {
    val argS = arg.asExternal.toAny.asInstanceOf[String]
    if (argS.isEmpty) Value.VOption.none
    else {
      val nextOff = argS.offsetByCodePoints(0, 1)
      val head = argS.substring(0, nextOff)
      val tail = argS.substring(nextOff)
      Value.VOption.some(
        Value.Tuple(Value.ExternalValue(head), Value.ExternalValue(tail))
      )
    }
  }

  def tail_or_empty_String(arg: Value): Value = {
    val argS = arg.asExternal.toAny.asInstanceOf[String]
    if (argS.isEmpty) Value.Str("")
    else {
      val nextOff = argS.offsetByCodePoints(0, 1)
      Value.Str(argS.substring(nextOff))
    }
  }

  def char_Array_to_String(chars: Value): Value = {
    val arr = asArray(chars)
    val sb = new java.lang.StringBuilder
    var idx = 0
    while (idx < arr.len) {
      arr.data(arr.offset + idx) match {
        case Value.Str(s) => sb.append(s)
        case other        =>
          // $COVERAGE-OFF$
          sys.error(s"type error: $other")
        // $COVERAGE-ON$
      }
      idx = idx + 1
    }
    Value.Str(sb.toString)
  }
}
