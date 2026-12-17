package dev.bosatsu

import java.net.URI
import java.nio.charset.CharacterCodingException
import java.nio.file.{Path, Paths}

/** The default Unix provider accepts percent-quoted native bytes in file URIs.
  * Keep ordinary text on the fast path. A provider which cannot round-trip an
  * entry must fail the listing rather than silently redirect later IO.
  */
private[bosatsu] object JvmPathBytes {
  private val windows = Platform.detectOs() eq OsPlatformId.Windows
  private lazy val utf8 =
    "UTF-8".equalsIgnoreCase(System.getProperty("sun.jnu.encoding"))

  def toPath(bytes: PredefImpl.BytesValue): Path =
    bytes.data.decodeUtf8Slice(bytes.offset, bytes.len) match {
      case Right(s) if windows || utf8 => Paths.get(s)
      case _ if windows                => throw new CharacterCodingException
      case _                           =>
        val url = new StringBuilder("file:///")
        val digits = "0123456789ABCDEF"
        var i = 0
        while (i < bytes.len) {
          val b = bytes.data(bytes.offset + i) & 255
          if (b == 0) throw new CharacterCodingException
          val _ =
            if (b == 47) url.append('/')
            else url.append('%').append(digits(b >> 4)).append(digits(b & 15))
          i += 1
        }
        val absolute = Paths.get(URI.create(url.result()))
        // relativize would normalize '.' and '..' across symlinks.
        if (bytes.len == 0) throw new CharacterCodingException
        if (bytes.data(bytes.offset) == 47) absolute
        else absolute.subpath(0, absolute.getNameCount)
    }

  def text(path: Path): String = {
    val str = path.toString
    if (!PredefImpl.isUnicode(str) || !Paths.get(str).equals(path))
      throw new CharacterCodingException
    if (windows) str.replace('\\', '/') else str
  }

  def fileNameBytes(entry: Path): Bytes = {
    val name = entry.getFileName
    val str = name.toString
    val bytes =
      if (windows) Bytes.fromUTF8String(text(name))
      else if (utf8 && Paths.get(str).equals(name)) Bytes.fromUTF8String(str)
      else fromPath(entry)
    // The URI fallback uses an absolute path. Keep only its last
    // component so the result retains the caller's exact directory.
    var start = bytes.length
    while (start > 0 && bytes(start - 1) != 47) start -= 1
    if (start == 0) bytes
    else
      Bytes.unsafeFromArray(
        java.util.Arrays
          .copyOfRange(bytes.unsafeReadOnlyView, start, bytes.length)
      )
  }

  def child(base: PredefImpl.BytesValue, entry: Path): Bytes = {
    val bytes = fileNameBytes(entry)
    val prefix =
      base.len + (if (base.data(base.offset + base.len - 1) == 47) 0 else 1)
    val result = new Array[Byte](prefix + bytes.length)
    System.arraycopy(
      base.data.unsafeReadOnlyView,
      base.offset,
      result,
      0,
      base.len
    )
    if (prefix > base.len) result(base.len) = 47
    System.arraycopy(bytes.unsafeReadOnlyView, 0, result, prefix, bytes.length)
    Bytes.unsafeFromArray(result)
  }

  def fromPath(path: Path): Bytes = {
    val s = path.toString
    if (windows) Bytes.fromUTF8String(text(path))
    else if (utf8 && Paths.get(s).equals(path)) Bytes.fromUTF8String(s)
    else {
      // getPath would decode with replacement. Decode percent triplets
      // ourselves, retaining literal '+', '%' and non-UTF-8 bytes.
      val raw = path.toUri.getRawPath.stripSuffix("/")
      val out = new Array[Byte](raw.length)
      var i = 0
      var n = 0
      while (i < raw.length) {
        val c = raw(i)
        if (c == '%') {
          out(n) = Integer.parseInt(raw.substring(i + 1, i + 3), 16).toByte
          i += 3
        } else {
          if (c > 127) throw new CharacterCodingException
          out(n) = c.toByte
          i += 1
        }
        n += 1
      }
      val result = Bytes.unsafeFromArray(java.util.Arrays.copyOf(out, n))
      if (
        !toPath(PredefImpl.BytesValue(result, 0, n)).equals(path.toAbsolutePath)
      )
        throw new CharacterCodingException
      result
    }
  }
}
