package upickle.core

import java.nio.charset.StandardCharsets

import scala.annotation.switch

object RenderUtils{

  final val hexChars: Array[Int] = {
    val arr = new Array[Int](128)
    var i = 0
    while (i < 10) { arr(i + '0') = i; i += 1 }
    i = 0
    while (i < 16) { arr(i + 'a') = 10 + i; arr(i + 'A') = 10 + i; i += 1 }
    arr
  }
  def hex(i: Int): Int = hexChars(i)

  def toHex(nibble: Int): Char = (nibble + (if (nibble >= 10) 87 else 48)).toChar

  /**
    * Attempts to write the given [[CharSequence]] into the given [[ByteBuilder]].
    *
    * Optimistically treats the characters as ASCII characters, which can be
    * directly converted to bytes and written. Only if we encounter a unicode
    * character do we fall back to the slow path of constructing a
    * [[java.lang.String]] which we UTF-8 encode before adding the to output.
    */
  final def escapeByte(unicodeCharBuilder: upickle.core.CharBuilder,
                       sb: upickle.core.ByteBuilder,
                       s: CharSequence,
                       escapeUnicode: Boolean,
                       wrapQuotes: Boolean): Unit = {

    val len = s.length
    if (wrapQuotes) sb.append('"')
    var i = 0
    // Split the loop based on `escapeUnicode`,
    // to avoid repeating the check within the hot loop
    if (escapeUnicode){
      while (i < len) {
        val c = s.charAt(i)
        if (!ByteUtils.appendEscapedByte(sb, c, i)) {
          if (c < ' ' || c > 127) { ByteUtils.escapeSingleByteUnicodeEscape(sb, i, c) }
          else { i = ByteUtils.appendSimpleStringSectionNoUnicode(sb, i, len, s) }
        }
        i += 1
      }
    }else{
      while (i < len) {
        val c = s.charAt(i)
        if (!ByteUtils.appendEscapedByte(sb, c, i)) {
          if (c < ' ') { ByteUtils.escapeSingleByteUnicodeEscape(sb, i, c) }
          else if (c <= '~') { i = ByteUtils.appendSimpleStringSectionNoUnicode(sb, i, len, s) }
          else {
            // If we hit a unicode character, fall back to `escapeSingleByteUnicodeRaw`
            // to handle the remainder of the string. Somehow this benchmarks almost
            // twice as fast as trying to handle the unicode characters directly in this
            // method, for unclear reasons (???)
            escapeSingleByteUnicodeRaw(
              unicodeCharBuilder, sb, s, false, i, len, wrapQuotes
            )
            return
          }
        }
        i += 1
      }
    }

    if (wrapQuotes) sb.append('"')
  }

  def escapeSingleByteUnicodeRaw(unicodeCharBuilder: CharBuilder,
                                 sb: ByteBuilder,
                                 s: CharSequence,
                                 escapeUnicode: Boolean,
                                 i0: Int,
                                 len0: Int,
                                 wrapQuotes: Boolean): Unit = {
    // Take the unicodeCharBuilder's Array[Char] containing potentially unicode characters and write
    // them as UTF-8 bytes in sb's Array[Byte]
    //
    // Somehow aggregating the unicode string in `unicodeCharBuilder` and then
    // looping over the chars here is more than twice as fast as doing the same
    // logic in the main `escapeByte` work loop. It's also a lot faster than
    // calling `.makeString().getBytes(UTF_8)` on `unicodeCharBuilder`, since
    // we don't allocate a temporary String and Array[Byte]
    //
    // Encode as UTF-8 following the table in RFC 3629, section 3: read one
    // code point (joining a surrogate pair), then write 1 to 4 bytes for it.

    unicodeCharBuilder.reset()
    escapeChar0(i0, len0, unicodeCharBuilder, s, escapeUnicode, wrapQuotes)

    val chars: Array[Char] = unicodeCharBuilder.arr
    val n = unicodeCharBuilder.length
    sb.ensureLength(n * 3) // worst case
    val out: Array[Byte] = sb.arr
    var src = 0
    var dst = sb.length
    while (src < n) {
      var cp: Int = chars(src)
      src += 1
      if (cp >= 0xd800 && cp <= 0xdfff) {
        if (cp >= 0xdc00) throw new Exception("malformed")
        if (src >= n) throw new Exception("overflow")
        val low: Int = chars(src)
        if (low < 0xdc00 || low > 0xdfff) throw new Exception("malformed")
        src += 1
        cp = 0x10000 + ((cp - 0xd800) << 10) + (low - 0xdc00)
      }
      if (cp < 0x80) {
        out(dst) = cp.toByte
        dst += 1
      } else if (cp < 0x800) {
        out(dst) = (0xc0 | (cp >> 6)).toByte
        out(dst + 1) = (0x80 | (cp & 0x3f)).toByte
        dst += 2
      } else if (cp < 0x10000) {
        out(dst) = (0xe0 | (cp >> 12)).toByte
        out(dst + 1) = (0x80 | ((cp >> 6) & 0x3f)).toByte
        out(dst + 2) = (0x80 | (cp & 0x3f)).toByte
        dst += 3
      } else {
        out(dst) = (0xf0 | (cp >> 18)).toByte
        out(dst + 1) = (0x80 | ((cp >> 12) & 0x3f)).toByte
        out(dst + 2) = (0x80 | ((cp >> 6) & 0x3f)).toByte
        out(dst + 3) = (0x80 | (cp & 0x3f)).toByte
        dst += 4
      }
    }
    sb.length = dst
  }

  def escapeChar(unicodeCharBuilder: upickle.core.CharBuilder,
                 sb: upickle.core.CharBuilder,
                 s: CharSequence,
                 escapeUnicode: Boolean,
                 wrapQuotes: Boolean) = {
    val len = s.length
    if (wrapQuotes) sb.append('"')
    escapeChar0(0, len, sb, s, escapeUnicode, wrapQuotes)
  }

  final def escapeChar0(i0: Int,
                        len: Int,
                        sb: upickle.core.CharBuilder,
                        s: CharSequence,
                        escapeUnicode: Boolean,
                        wrapQuotes: Boolean): upickle.core.CharBuilder = {
    var i = i0

    // Split the loop based on `escapeUnicode`,
    // to avoid repeating the check within the hot loop
    if (escapeUnicode){
      while (i < len) {
        val c = s.charAt(i)
        if (!CharUtils.appendEscapedChar(sb, c, i)) {
          if (c < ' ' || c > 127) { CharUtils.escapeSingleCharUnicodeEscape(sb, i, c) }
          else { i = CharUtils.appendSimpleStringSectionNoUnicode(sb, i, len, s) }
        }
        i += 1
      }
    }else{
      while (i < len) {
        val c = s.charAt(i)
        if (!CharUtils.appendEscapedChar(sb, c, i)) {
          if (c < ' ') { CharUtils.escapeSingleCharUnicodeEscape(sb, i, c) }
          else { i = CharUtils.appendSimpleStringSection(sb, i, len, s) }
        }
        i += 1
      }
    }

    if (wrapQuotes) sb.append('"')
    sb
  }

  // Number of chars needed to print x in decimal, sign included.
  def intStringSize(x: Int): Int =
    if (x >= 0) positiveIntDigits(x)
    else if (x == Int.MinValue) 11
    else positiveIntDigits(-x) + 1

  def longStringSize(x: Long): Int =
    if (x >= 0) positiveLongDigits(x)
    else if (x == Long.MinValue) 20
    else positiveLongDigits(-x) + 1

  private def positiveIntDigits(x: Int): Int =
    if (x < 100000) {
      if (x < 100) { if (x < 10) 1 else 2 }
      else if (x < 1000) 3
      else if (x < 10000) 4
      else 5
    } else {
      if (x < 10000000) { if (x < 1000000) 6 else 7 }
      else if (x < 100000000) 8
      else if (x < 1000000000) 9
      else 10
    }

  private def positiveLongDigits(x: Long): Int =
    if (x <= Int.MaxValue) positiveIntDigits(x.toInt)
    else {
      var digits = 10
      var rest = x / 10000000000L
      while (rest > 0) { digits += 1; rest /= 10 }
      digits
    }
}

