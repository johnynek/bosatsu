#include "bosatsu_ext_Bosatsu_l_Predef.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

// a is a List[Char]
BValue ___bsts_g_Bosatsu_l_Predef_l_char__List__to__String(BValue a) {
  BValue amut = a;
  ENUM_TAG v = get_variant_tagless(amut, 1);
  if (v == 0) {
    return bsts_string_from_utf8_bytes_static(0, NULL);
  }

  size_t total_len = 0;
  while (v != 0) {
    BValue ch = bsts_list_head(amut);
    BSTS_String_View view = bsts_string_view_ref(&ch);
    total_len += view.len;
    amut = bsts_list_tail(amut);
    v = get_variant_tagless(amut, 1);
  }

  BValue res = bsts_string_mut(total_len);
  char* out = bsts_string_utf8_bytes_mut(res);
  amut = a;
  v = get_variant_tagless(amut, 1);

  while (v != 0) {
    BValue ch = bsts_list_head(amut);
    BSTS_String_View view = bsts_string_view_ref(&ch);
    memcpy(out, view.bytes, view.len);
    out += view.len;
    amut = bsts_list_tail(amut);
    v = get_variant_tagless(amut, 1);
  }

  return res;
}

// a is a List[String]
BValue ___bsts_g_Bosatsu_l_Predef_l_concat__String(BValue a) {
  BValue amut = a;
  BValue res;
  ENUM_TAG v = get_variant_tagless(amut, 1);
  if (v == 0) {
    // this is the empty list
    return bsts_string_from_utf8_bytes_static(0, NULL);
  }
  // otherwise we have at least one
  size_t total_len = 0;
  size_t count = 0;
  while (v != 0) {
    BValue str = bsts_list_head(amut);
    amut = bsts_list_tail(amut);
    v = get_variant_tagless(amut, 1);
    total_len += bsts_string_utf8_len_ref(&str);
    count++;
  }
  // now we know the total length and count
  if (count == 1) {
    // this is List(s), just increment the ref count of s and return
    res = bsts_list_head(a);
  }
  else {
    // we allocate some bytes and copy
    res = bsts_string_mut(total_len);
    char* bytes = bsts_string_utf8_bytes_mut(res);
    char* current_pos = bytes;
    // reset to go through the list
    amut = a;
    v = get_variant_tagless(amut, 1);
    while (v != 0) {
      BValue str = bsts_list_head(amut);
      BSTS_String_View view = bsts_string_view_ref(&str);
      memcpy(current_pos, view.bytes, view.len);
      current_pos += view.len;
      amut = bsts_list_tail(amut);
      v = get_variant_tagless(amut, 1);
    }
  }

  return res;
}

BValue ___bsts_g_Bosatsu_l_Predef_l_gcd__Int(BValue a, BValue b) {
  BValue zero = bsts_integer_from_int(0);
  while(!bsts_integer_equals(b, zero)) {
    BValue tb = b;

    // only the remainder is needed, and for small Ints this allocates nothing
    b = bsts_integer_mod(a, b);
    a = tb;
  }

  return a;
}

BValue ___bsts_g_Bosatsu_l_Predef_l_int__to__Char(BValue a) {
  BValue zero = bsts_integer_from_int(0);
  BValue max_cp = bsts_integer_from_int(0x10FFFF);
  if ((bsts_integer_cmp(a, zero) < 0) || (bsts_integer_cmp(a, max_cp) > 0)) {
    return bsts_option_none();
  }

  BValue surrogate_start = bsts_integer_from_int(0xD800);
  BValue surrogate_end = bsts_integer_from_int(0xDFFF);
  if ((bsts_integer_cmp(a, surrogate_start) >= 0) && (bsts_integer_cmp(a, surrogate_end) <= 0)) {
    return bsts_option_none();
  }

  int32_t codepoint = bsts_integer_to_int32(a);
  return bsts_option_some(bsts_char_from_code_point(codepoint));
}

BValue ___bsts_g_Bosatsu_l_Predef_l_partition__String(BValue a, BValue b) {
  size_t blen = bsts_string_utf8_len_ref(&b);
  BValue res;
  if (blen == 0) {
    // the result has to give proper substrings, so here we return None
    return bsts_option_none();
  }
  int64_t found = bsts_string_find(a, b, 0);
  if (found < 0) {
    // return None
    return bsts_option_none();
  }
  size_t offset = (size_t)found;
  // we return substrings
  // Some((x, y)) with x = a[0:offset], y = a[offset + b.len():]
  BValue x = bsts_string_substring(a, 0, offset);
  BValue y = bsts_string_substring_tail(a, offset + blen);
  res = bsts_option_some(alloc_struct2(x, y));

  return res;
}

BValue ___bsts_g_Bosatsu_l_Predef_l_rpartition__String(BValue a, BValue b) {
  size_t blen = bsts_string_utf8_len_ref(&b);
  if (blen == 0) {
    // the result has to give proper substrings, so here we return None
    return bsts_option_none();
  }
  size_t alen = bsts_string_utf8_len_ref(&a);
  int64_t found = bsts_string_rfind(a, b, alen);
  if (found < 0) {
    // return None
    return bsts_option_none();
  }
  size_t offset = (size_t)found;
  // we return substrings
  // Some((x, y)) with x = a[0:offset], y = a[offset + b.len():]
  BValue x = bsts_string_substring(a, 0, offset);
  BValue y = bsts_string_substring_tail(a, offset + blen);
  return bsts_option_some(alloc_struct2(x, y));
}

BValue ___bsts_g_Bosatsu_l_Predef_l_uncons__String(BValue a) {
  size_t alen = bsts_string_utf8_len_ref(&a);
  if (alen == 0) {
    return bsts_option_none();
  }

  // a is nonempty, valid UTF-8, so its first code point has 1 to 4 bytes
  size_t head_bytes = (size_t)bsts_string_code_point_bytes(a, 0);
  BValue head = bsts_string_char_at(a, 0);
  BValue tail = bsts_string_substring_tail(a, head_bytes);
  return bsts_option_some(alloc_struct2(head, tail));
}

BValue ___bsts_g_Bosatsu_l_Predef_l_tail__or__empty__String(BValue a) {
  size_t alen = bsts_string_utf8_len_ref(&a);
  if (alen == 0) {
    return bsts_string_from_utf8_bytes_static(0, NULL);
  }

  // as in uncons_String, the first code point has 1 to 4 bytes
  size_t head_bytes = (size_t)bsts_string_code_point_bytes(a, 0);
  return bsts_string_substring_tail(a, head_bytes);
}

BValue ___bsts_g_Bosatsu_l_Predef_l_shift__right__Int(BValue a, BValue b) {
  BValue negb = bsts_integer_negate(b);
  return bsts_integer_shift_left(a, negb);
}

BValue ___bsts_g_Bosatsu_l_Predef_l_trace(BValue a, BValue b) {
  bsts_string_println(a);
  return b;
}

