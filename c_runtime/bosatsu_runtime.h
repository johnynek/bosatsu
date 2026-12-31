#ifndef BOSATSU_RUNTIME_H
#define BOSATSU_RUNTIME_H

#include <float.h>
#include <stdatomic.h>
#include <stdint.h>
#include <stddef.h>
#include <string.h>

// Bump this number AND ClangGen.runtimeAbi whenever older generated C or
// compiled externals could misinterpret a value or call the wrong interface.
// This includes changes to tags, layouts, calling conventions and the meaning
// of a BValue argument or result, even when the C prototype stays the same.
// Review the layout checks in test_external.c when bumping the ABI.
// Compatible additions need no bump. This version is independent of releases.
//
// Generated C checks the header and calls the matching versioned symbol.
// Derive the definition from this number so a mismatched archive fails to
// link too. Never alias an older entry point to an incompatible version.
#define BSTS_RUNTIME_ABI 3
#define BSTS_GC_INIT_NAME_(abi) bsts_gc_init_abi_##abi
#define BSTS_GC_INIT_NAME(abi) BSTS_GC_INIT_NAME_(abi)
#define BSTS_GC_INIT BSTS_GC_INIT_NAME(BSTS_RUNTIME_ABI)

/*
 * How Bosatsu values are represented.
 *
 * Every value is one 64-bit word, a BValue. Generated code and externals know
 * the type of each value they touch, so the encodings below only have to be
 * distinguishable within one type.
 *
 *   - A pointer to a GC-managed or static object. Its low two bits are 00.
 *   - An immediate, with low two bits 01: the payload is in the upper 62 bits.
 *
 * By type:
 *   - enums none of whose variants has fields (Bool, Comparison, ...): the
 *     variant number itself, 0, 1, 2, ... (bsts_tag_value, bsts_tag_of).
 *   - other enums: a variant without fields is the immediate (tag << 2) | 1
 *     (alloc_enum0). A variant with fields is a pointer to the fields. If
 *     more than one variant of the enum has fields the object starts with a
 *     word holding the tag (alloc_enumN, get_variant, get_enum_index). If
 *     exactly one variant has fields (Option, List, ...) being a pointer
 *     already identifies it, and the object is just the fields
 *     (alloc_taglessN, get_variant_tagless, get_tagless_index).
 *   - structs: a pointer to the fields, with no header. A struct with one
 *     field is its field, and a struct with no fields is the immediate 1.
 *   - Int: any odd word is a small integer, the value in the upper 63 bits.
 *     Larger values are pointers to a sign and magnitude.
 *   - Nat-like enums (zero, succ(n)): the small integer encoding.
 *   - Int64 and Float64: the raw 64 bits.
 *   - Matchless string cursors: raw size_t byte offsets in their subject.
 *   - Char: the code point's UTF-8 bytes, packed into an immediate.
 *   - Array: a pointer to a BSTS_Array.
 *   - String and Bytes: either an immediate holding up to 5 bytes or a
 *     pointer to a BSTS_String or BSTS_Bytes, even for short values.
 *   - functions: a pointer to a BSTS_Closure.
 */
typedef uintptr_t BValue;
// Bosatsu requires a 64-bit platform: Int64 and Float64 values are packed
// directly into a BValue, so a narrower BValue would silently truncate them.
_Static_assert(sizeof(BValue) == 8, "Bosatsu requires a 64-bit platform (BValue must be 64 bits)");
_Static_assert(sizeof(void*) == 8 && sizeof(size_t) == 8, "Bosatsu requires 64-bit pointers and sizes");
_Static_assert(sizeof(double) == 8 && FLT_RADIX == 2 && DBL_MANT_DIG == 53 &&
               DBL_MIN_EXP == -1021 && DBL_MAX_EXP == 1024,
               "Bosatsu Float64 requires binary64 doubles");
typedef uint32_t ENUM_TAG;

// First-class single-field constructors (e.g. Duration) are boxed as
// functions. Their values use the same erased representation as direct calls.
static inline BValue alloc_struct1(BValue value) {
  return value;
}

#define BSTS_BVALUE_NULL ((BValue)0)

#if defined(__GNUC__) || defined(__clang__)
#define BSTS_LIKELY(cond) __builtin_expect(!!(cond), 1)
#define BSTS_UNLIKELY(cond) __builtin_expect(!!(cond), 0)
#else
#define BSTS_LIKELY(cond) (cond)
#define BSTS_UNLIKELY(cond) (cond)
#endif

static inline BValue bsts_bvalue_from_ptr(const void* ptr) {
  return (BValue)(uintptr_t)ptr;
}

static inline void* bsts_bvalue_to_ptr(BValue value) {
  return (void*)(uintptr_t)value;
}

static inline const void* bsts_bvalue_to_const_ptr(BValue value) {
  return (const void*)(uintptr_t)value;
}

#define BSTS_VALUE_FROM_PTR(ptr) bsts_bvalue_from_ptr((const void*)(ptr))
#define BSTS_PTR(type, value) ((type*)bsts_bvalue_to_ptr((value)))
#define BSTS_CONST_PTR(type, value) ((const type*)bsts_bvalue_to_const_ptr((value)))

// A String is shorter than 2^63 bytes, so that every offset into one, and
// its length, fits in an int64_t.
#define BSTS_STRING_MAX_LEN ((((size_t)1) << 63) - 1)

#define BSTS_SMALL_INT_PAYLOAD_BITS 63
#define BSTS_SMALL_INT_MIN (-(INT64_C(1) << 62))
#define BSTS_SMALL_INT_MAX ((INT64_C(1) << 62) - 1)

typedef struct BSTS_String_View {
  size_t len;
  const char* bytes;
} BSTS_String_View;

// The layout of a String that is not an immediate: `len` bytes of UTF-8
// starting at `bytes`. It has the same field offsets as BSTS_Bytes below.
// The immediate encodings are identical. Heap headers have distinct C
// types. Share the byte storage between them without casting the headers.
// Generated code builds static strings with BSTS_STATIC_STRING_INIT and
// may read both fields.
//   - bytes[0] through bytes[len - 1] are well-formed UTF-8. They are not
//     written once Bosatsu code can see the String, and nothing promises a
//     NUL after them.
//   - bytes may point into the String's own allocation (bsts_string_alloc puts
//     the bytes straight after the header), into the storage of another
//     String or of a Bytes, or at static data. See "Pointers into the middle
//     of an allocation" below.
//   - A String of at most BSTS_TINY_STRING_MAX_LEN bytes is usually an
//     immediate, but may also have this form, so its length says nothing
//     about which one a value is.
// The header is two words, the collector's smallest cell.
typedef struct BSTS_String {
  const char* bytes;
  size_t len;
} BSTS_String;
_Static_assert(sizeof(BSTS_String) == 2 * sizeof(size_t), "a String header must stay two words");

// Compile-time initializer for static external string objects.
#define BSTS_STATIC_STRING_INIT(len_value, bytes_value) \
  { (bytes_value), (size_t)(len_value) }

// Nat values are encoded in integers
#define BSTS_NAT_0 ((BValue)((uintptr_t)0x1))
#define BSTS_NAT_SUCC(n) ((BValue)((n) + (BValue)((uintptr_t)2)))
#define BSTS_NAT_PREV(n) ((BValue)((n) - (BValue)((uintptr_t)2)))
#define BSTS_NAT_IS_0(n) ((n) == BSTS_NAT_0)
#define BSTS_NAT_GT_0(n) ((n) != BSTS_NAT_0)

// Finalizer for non-GC payloads stored via alloc_external.
typedef void (*BSTS_FreeFn)(void*);
// A function which constructs a BValue
typedef BValue (*BConstruct)(void);

// The accessors below are defined here, not in bosatsu_runtime.c, so that
// generated code can inline them: each is one or two instructions, and
// pattern matching does little else.

// Use this only for types that distinguish pointers from immediates by
// the low bit. Raw Int64 and Float64 values, unboxed enum tags and erased
// structs can have arbitrary low bits.
static inline _Bool bsts_is_immediate(BValue v) {
  return (v & (BValue)0x1) != 0;
}

// A struct of arity >= 2 is an array of exactly that many BValues.
// A boxed tagless variant uses the same array layout, even at arity one.
// The caller knows the arity from the type. There is no length or header.
// A zero-field struct is unit and a one-field struct is its field. Neither
// can be indexed. Only read fields in range, in declaration order.
static inline const BValue* bsts_struct_fields(BValue v) {
  return BSTS_CONST_PTR(BValue, v);
}
static inline BValue get_struct_index(BValue v, int idx) {
  return bsts_struct_fields(v)[idx];
}

// Enums none of whose variants has fields, such as Bool and Comparison: the
// value is the variant number.
static inline BValue bsts_tag_value(ENUM_TAG tag) {
  return (BValue)tag;
}
static inline ENUM_TAG bsts_tag_of(BValue v) {
  return (ENUM_TAG)v;
}

// A variant without fields, of an enum that also has variants with fields.
// It is an immediate, so that it is never mistaken for one of those.
static inline BValue alloc_enum0(ENUM_TAG tag) {
  return (BValue)((((uintptr_t)tag) << 2) | ((uintptr_t)0x1));
}

// The tag of a variant made by alloc_enum0.
static inline ENUM_TAG get_variant_value(BValue v) {
  return (ENUM_TAG)(v >> 2);
}

// Enums with two or more variants that have fields. Such a variant is a
// pointer to a word holding its tag, followed by its fields (alloc_enumN).
// The rest of the first word is padding. Read the tag through its own
// type, then use the active variant's arity to index fields. A tag and
// its fields do not form an array of BValues.
typedef struct BSTS_Enum {
  ENUM_TAG tag;
  BValue fields[];
} BSTS_Enum;

_Static_assert(offsetof(BSTS_Enum, fields) == sizeof(BValue),
               "enum fields must start one word after the tag");
_Static_assert(sizeof(BSTS_Enum) == sizeof(BValue),
               "the enum header must occupy one word");

// &BValue -> Tag
static inline ENUM_TAG get_variant(BValue v) {
  if (bsts_is_immediate(v)) return get_variant_value(v);
  return BSTS_CONST_PTR(BSTS_Enum, v)->tag;
}
// (&BValue, int) -> &BValue
static inline BValue get_enum_index(BValue v, int idx) {
  return BSTS_CONST_PTR(BSTS_Enum, v)->fields[idx];
}

// Enums with exactly one variant that has fields, such as Option and List.
// Only that variant is a pointer, so it needs no tag: it is a pointer to its
// fields (alloc_taglessN), and telling the variants apart reads no memory.
// The fields form a BValue array in declaration order, even at arity one.
//
// The variant is always an object of its own, even with a single field: a
// Some(x) is a pointer to a cell that holds x, and never x itself. That is
// unlike a struct with one field, which is its field, because here the
// value has to be told from the variants without fields, and a field can
// be any word. The Int64 1, True, the Int 0, "" and an inner None are all
// the word that None is, and the raw bits of an Int64 or a Float64 can be
// any immediate or any pointer.

// Whether v is the variant that has fields.
static inline _Bool bsts_is_tagless_boxed(BValue v) {
  return !bsts_is_immediate(v);
}
// boxed_variant is the tag of the one variant that has fields.
// (&BValue, Tag) -> Tag
static inline ENUM_TAG get_variant_tagless(BValue v, ENUM_TAG boxed_variant) {
  return bsts_is_immediate(v) ? get_variant_value(v) : boxed_variant;
}
// (&BValue, int) -> &BValue
static inline BValue get_tagless_index(BValue v, int idx) {
  return bsts_struct_fields(v)[idx];
}

// Both the copy and static constructors require well-formed UTF-8.
BValue bsts_string_from_utf8_bytes_copy(size_t len, const char* bytes);
// Allocate a fresh String and give the caller exclusive access to its
// buffer in *out. Fill all len bytes with valid UTF-8 before reading or
// sharing the String. Never write through *out after publishing the value.
// Even a short String built this way has a heap header.
BValue bsts_string_alloc(size_t len, char** out);
// A String of bytes[0..len) that does not copy them, unless it is short
// enough to hold them itself. The bytes must not change, and must last as
// long as the String: static storage does, and so does memory the collector
// owns, which the String keeps alive.
BValue bsts_string_from_utf8_bytes_static(size_t len, const char* bytes);
// A String of bytes[0..len), for bytes that may not be UTF-8, such as bytes
// from the operating system. It replaces each maximal subpart of an
// ill-formed sequence with U+FFFD, as Unicode chapter 3.9 ("U+FFFD
// Substitution of Maximal Subparts") recommends, and as the JVM's UTF-8
// decoder and Python's errors="replace" do. A maximal subpart is the longest
// prefix of a well-formed code point, or one byte when no well-formed code
// point starts with it: "a F1 80 80 E1 80 C2 b" becomes
// "a U+FFFD U+FFFD U+FFFD b". Well-formed input costs one bsts_utf8_is_valid
// pass and a copy.
BValue bsts_string_from_utf8_lossy(size_t len, const char* bytes);
/*
 * write the codepoint into bytes, which must be >= 4 in length
 * and return the number of bytes written
 */
int bsts_string_code_point_to_utf8(int codepoint, char* bytes);
// (&String, &String) -> Bool: the comparison of the bytes, which
// bsts_string_equals, below, reaches only when a word compare cannot decide
_Bool bsts_string_equals_slow(BValue left, BValue right);
// (&String, &String) -> int in {-1, 0, 1}
int bsts_string_cmp(BValue left, BValue right);
// &String -> int (length in bytes)
size_t bsts_string_utf8_len_ref(const BValue* str);
// Return a view into string bytes. For an immediate the bytes pointer is
// into the provided BValue storage and is valid while that storage is alive.
BSTS_String_View bsts_string_view_ref(const BValue* str);
const char* bsts_string_utf8_bytes_ref(const BValue* str);
// Whether bytes[0..len) is well-formed UTF-8 (Unicode Table 3-7): no overlong
// forms, surrogates, code points above U+10FFFF, or cut-off code points.
_Bool bsts_utf8_is_valid(const char* bytes, size_t len);
// Whether bytes[0..len) is a prefix of some well-formed UTF-8: well-formed
// UTF-8, then possibly the first 1 to 3 bytes of one more code point, which
// later bytes could complete. If so, sets *complete_len to the length before
// those bytes, which is len when bytes[0..len) is well-formed.
_Bool bsts_utf8_is_valid_prefix(const char* bytes, size_t len, size_t* complete_len);

// Byte offsets and lengths are size_t, since a string can be longer than
// INT_MAX bytes. Searches return an int64_t, which holds every offset into a
// string (they are at most BSTS_STRING_MAX_LEN) as well as -1 for no match.

// How many bytes is the codepoint at this offset, 1, 2, 3, 4, or -1 on error
// (&String, size_t) -> int
int bsts_string_code_point_bytes(BValue, size_t offset);

// (&String, size_t) -> char
BValue bsts_string_char_at(BValue, size_t offset);

// The bytes [start, end). Both substring functions return 0 (not a
// String) for reversed or out-of-bounds ranges or an endpoint inside a
// UTF-8 code point, even when the requested range is empty.
// (&string, size_t, size_t) -> string
BValue bsts_string_substring(BValue, size_t start, size_t end);

// (&String, size_t) -> String
BValue bsts_string_substring_tail(BValue, size_t byte_offset);

// return -1 if the needle isn't in the haystack, else the least offset >= start it was found
// (&string, string, size_t) -> int64_t
int64_t bsts_string_find(BValue haystack, BValue needle, size_t start);
/*
 * search from right to left.
 * return -1 if the needle isn't in the haystack, else the greatest offset <= start it was found.
 * A start past the last offset the needle fits at searches from that offset,
 * so passing the haystack's length searches the whole haystack.
 * (&string, string, size_t) -> int64_t
 */
int64_t bsts_string_rfind(BValue haystack, BValue needle, size_t start);
// &String -> Unit
void bsts_string_print(BValue v);
// &String -> Unit
void bsts_string_println(BValue v);

static inline BValue bsts_unit_value(void) {
  return (BValue)0x1;
}

// Tiny strings: up to 5 bytes of UTF-8 packed into an immediate. The low
// byte holds the tag and the length, and the bytes follow in memory order,
// so that the address of a tiny string's BValue, plus one, is its bytes.
#if defined(__BYTE_ORDER__) && (__BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__)
#define BSTS_IS_LITTLE_ENDIAN 1
#elif defined(__BYTE_ORDER__) && (__BYTE_ORDER__ == __ORDER_BIG_ENDIAN__)
#define BSTS_IS_LITTLE_ENDIAN 0
#elif defined(_WIN32)
#define BSTS_IS_LITTLE_ENDIAN 1
#else
#error "Unsupported byte order for Bosatsu tiny string layout"
#endif

#define BSTS_TINY_STRING_MAX_LEN ((size_t)5)

static inline uintptr_t bsts_tiny_string_shift(size_t idx) {
#if BSTS_IS_LITTLE_ENDIAN
  return (uintptr_t)(8 * (idx + 1));
#else
  return (uintptr_t)(48 - (8 * idx));
#endif
}

static inline size_t bsts_tiny_string_len(BValue value) {
  return (size_t)((value >> 2) & (BValue)0x7);
}

// The bytes of an immediate String or Bytes. They are in the word itself,
// so the pointer is into `*value_ref`, and is good only while that word
// stays where it is and unchanged.
static inline const char* bsts_tiny_string_data_ptr(const BValue* value_ref) {
  return ((const char*)(const void*)value_ref) + 1;
}

static inline unsigned char bsts_tiny_string_u8_at(BValue value, size_t idx) {
  return (unsigned char)((value >> bsts_tiny_string_shift(idx)) & 0xFF);
}

static inline BValue bsts_tiny_string_from_bytes(size_t len, const char* bytes) {
  uintptr_t packed = (uintptr_t)0x1 | ((uintptr_t)len << 2);
  for (size_t i = 0; i < len; i++) {
    packed |= ((uintptr_t)(unsigned char)bytes[i]) << bsts_tiny_string_shift(i);
  }
  return (BValue)packed;
}

// The same value as a constant expression, which is how generated code
// writes a string literal of at most BSTS_TINY_STRING_MAX_LEN bytes. The
// bytes past len are 0, as bsts_tiny_string_from_bytes leaves them.
#if BSTS_IS_LITTLE_ENDIAN
#define BSTS_TINY_STRING_BYTE(idx, byte) \
  (((uintptr_t)(unsigned char)(byte)) << (8 * ((idx) + 1)))
#else
#define BSTS_TINY_STRING_BYTE(idx, byte) \
  (((uintptr_t)(unsigned char)(byte)) << (48 - (8 * (idx))))
#endif
#define BSTS_TINY_STRING_LITERAL(len, b0, b1, b2, b3, b4) \
  ((BValue)((uintptr_t)0x1 | ((uintptr_t)(len) << 2) | \
            BSTS_TINY_STRING_BYTE(0, b0) | BSTS_TINY_STRING_BYTE(1, b1) | \
            BSTS_TINY_STRING_BYTE(2, b2) | BSTS_TINY_STRING_BYTE(3, b3) | \
            BSTS_TINY_STRING_BYTE(4, b4)))

// (&String, &String) -> Bool
static inline _Bool bsts_string_equals(BValue left, BValue right) {
  if (left == right) return 1;
  // A string that is not a pointer is a tiny string, and two tiny strings
  // with the same bytes are the same word. A string behind a pointer can be
  // as short as a tiny one, so a tiny string and a pointer need the bytes.
  if (bsts_is_immediate(left) && bsts_is_immediate(right)) return 0;
  return bsts_string_equals_slow(left, right);
}

// A Char is the tiny string of its UTF-8 bytes, so each code point has
// exactly one Char value, and two Chars are equal when their BValues are.
static inline BValue bsts_char_from_code_point(int codepoint) {
  // Char construction sites are type-directed: code points are valid Unicode
  // scalar values by construction.
  uintptr_t cp = (uintptr_t)codepoint;
  uintptr_t len;
  uintptr_t b0;
  uintptr_t b1 = 0;
  uintptr_t b2 = 0;
  uintptr_t b3 = 0;
  if (codepoint <= 0x7F) {
    b0 = cp;
    len = 1;
  } else if (codepoint <= 0x7FF) {
    b0 = 0xC0 | ((cp >> 6) & 0x1F);
    b1 = 0x80 | (cp & 0x3F);
    len = 2;
  } else if (codepoint <= 0xFFFF) {
    b0 = 0xE0 | ((cp >> 12) & 0x0F);
    b1 = 0x80 | ((cp >> 6) & 0x3F);
    b2 = 0x80 | (cp & 0x3F);
    len = 3;
  } else {
    b0 = 0xF0 | ((cp >> 18) & 0x07);
    b1 = 0x80 | ((cp >> 12) & 0x3F);
    b2 = 0x80 | ((cp >> 6) & 0x3F);
    b3 = 0x80 | (cp & 0x3F);
    len = 4;
  }
  return (BValue)((uintptr_t)0x1 | (len << 2) |
      (b0 << bsts_tiny_string_shift(0)) |
      (b1 << bsts_tiny_string_shift(1)) |
      (b2 << bsts_tiny_string_shift(2)) |
      (b3 << bsts_tiny_string_shift(3)));
}

static inline int bsts_char_code_point_from_value(BValue ch) {
  // Char values are tiny UTF-8 strings (len 1..4) by the typed frontend and
  // runtime constructors. We decode without re-validating the UTF-8.
  unsigned int b0 = bsts_tiny_string_u8_at(ch, 0);
  if (BSTS_LIKELY(b0 < 0x80)) return (int)b0;
  unsigned int b1 = bsts_tiny_string_u8_at(ch, 1);
  if (b0 < 0xE0) return (int)(((b0 & 0x1F) << 6) | (b1 & 0x3F));
  unsigned int b2 = bsts_tiny_string_u8_at(ch, 2);
  if (b0 < 0xF0) return (int)(((b0 & 0x0F) << 12) | ((b1 & 0x3F) << 6) | (b2 & 0x3F));
  unsigned int b3 = bsts_tiny_string_u8_at(ch, 3);
  return (int)(((b0 & 0x07) << 18) | ((b1 & 0x3F) << 12) | ((b2 & 0x3F) << 6) | (b3 & 0x3F));
}

// A small Int: any value that fits in 63 bits, which every int32_t does.
static inline BValue bsts_integer_from_int(int32_t small_int) {
  return (BValue)((((uint64_t)(int64_t)small_int) << 1) | (uint64_t)0x1);
}
// Construct from 64-bit values, using immediate representation when possible.
BValue bsts_integer_from_int64_slow(int64_t value);
static inline BValue bsts_integer_from_int64(int64_t value) {
  if (BSTS_LIKELY((value >= BSTS_SMALL_INT_MIN) && (value <= BSTS_SMALL_INT_MAX))) {
    return (BValue)((((uint64_t)value) << 1) | (uint64_t)0x1);
  }
  return bsts_integer_from_int64_slow(value);
}
BValue bsts_integer_from_uint64(uint64_t value);
int32_t bsts_integer_to_int32(BValue bint);
// Copy the magnitude in least-significant-word-first order. is_pos is
// true for positive values. Zero is canonical regardless of the sign.
BValue bsts_integer_from_words_copy(_Bool is_pos, size_t size, const uint32_t* words);
// Integer-specific helper: callers must already know the value is an Integer.
static inline _Bool bsts_integer_is_small(BValue value) {
  return (value & (BValue)((uintptr_t)0x1)) == (BValue)((uintptr_t)0x1);
}
// Integer-specific helper: callers must already know the value is a small Integer.
static inline int64_t bsts_integer_small_value(BValue value) {
  return ((int64_t)value) >> 1;
}

// A non-small Int points to this layout. Published values are immutable.
// Use integer->words. A flexible array member can start before the end
// of the padding included in sizeof(BSTS_Integer).
// sign is true for a negative number. words[0] holds the low 32 bits of
// the absolute value and words[len - 1] is nonzero.
typedef struct BSTS_Integer {
  size_t len;
  _Bool sign;
  uint32_t words[];
} BSTS_Integer;

// A read-only sign and magnitude for either encoding. The magnitude is in
// base 2^32, least significant word first, without leading zero words.
// Zero has one zero word and negative is false. For a small Int, words
// borrows the caller's two-word scratch buffer until it is reused. For a
// large Int, words borrows the Int's storage. Keep the source alive while
// using the view. Neither case allocates.
typedef struct {
  size_t len;
  _Bool negative;
  const uint32_t* words;
} BSTS_Integer_View;

static inline BSTS_Integer_View bsts_integer_view(BValue value, uint32_t scratch[2]) {
  if (bsts_integer_is_small(value)) {
    int64_t n = bsts_integer_small_value(value);
    // The small range excludes INT64_MIN.
    uint64_t magnitude = (uint64_t)(n < 0 ? -n : n);
    scratch[0] = (uint32_t)magnitude;
    scratch[1] = (uint32_t)(magnitude >> 32);
    return (BSTS_Integer_View){ scratch[1] == 0 ? 1u : 2u, n < 0, scratch };
  }
  const BSTS_Integer* big = BSTS_CONST_PTR(BSTS_Integer, value);
  return (BSTS_Integer_View){ big->len, big->sign, big->words };
}

// Arithmetic and comparison on Ints. Almost every Int is small, so the small
// cases are defined here, where generated code can inline them, and the rest
// is in bosatsu_runtime.c (the functions named _slow, which accept any Int).
//
// A small Int n is the word 2n + 1. Small Ints compare as their words do, as
// signed numbers, and the sums below are arranged to produce the encoded
// result directly: (2a + 1 - 1) + (2b + 1) is 2(a + b) + 1, and it overflows
// 64 bits exactly when a + b does not fit in 63.
#if defined(__GNUC__) || defined(__clang__)
#define BSTS_ADD_OVERFLOW(a, b, out) __builtin_add_overflow((a), (b), (out))
#define BSTS_SUB_OVERFLOW(a, b, out) __builtin_sub_overflow((a), (b), (out))
#define BSTS_MUL_OVERFLOW(a, b, out) __builtin_mul_overflow((a), (b), (out))
#else
static inline _Bool bsts_add_overflow_i64(int64_t a, int64_t b, int64_t* out) {
  if ((b > 0) ? (a > INT64_MAX - b) : (a < INT64_MIN - b)) return 1;
  *out = a + b;
  return 0;
}
static inline _Bool bsts_sub_overflow_i64(int64_t a, int64_t b, int64_t* out) {
  if ((b > 0) ? (a < INT64_MIN + b) : (a > INT64_MAX + b)) return 1;
  *out = a - b;
  return 0;
}
static inline _Bool bsts_mul_overflow_i64(int64_t a, int64_t b, int64_t* out) {
  if ((a == 0) || (b == 0)) {
    *out = 0;
    return 0;
  }
  if (a > 0) {
    if ((b > 0) ? (a > INT64_MAX / b) : (b < INT64_MIN / a)) return 1;
  } else {
    if ((b > 0) ? (a < INT64_MIN / b) : (a < INT64_MAX / b)) return 1;
  }
  *out = a * b;
  return 0;
}
#define BSTS_ADD_OVERFLOW(a, b, out) bsts_add_overflow_i64((a), (b), (out))
#define BSTS_SUB_OVERFLOW(a, b, out) bsts_sub_overflow_i64((a), (b), (out))
#define BSTS_MUL_OVERFLOW(a, b, out) bsts_mul_overflow_i64((a), (b), (out))
#endif

static inline _Bool bsts_integer_both_small(BValue left, BValue right) {
  return (left & right & (BValue)0x1) != 0;
}

int bsts_integer_cmp_zero_slow(BValue v);
// &Integer -> int in {-1, 0, 1}
static inline int bsts_integer_cmp_zero(BValue v) {
  if (BSTS_LIKELY(bsts_integer_is_small(v))) {
    // the word of zero is 1
    int64_t word = (int64_t)v;
    return (word > 1) - (word < 1);
  }
  return bsts_integer_cmp_zero_slow(v);
}
_Bool bsts_integer_is_zero(BValue v);

_Bool bsts_integer_equals_slow(BValue left, BValue right);
static inline _Bool bsts_integer_equals(BValue left, BValue right) {
  if (left == right) return 1;
  // two different small Ints are different numbers
  if (BSTS_LIKELY(bsts_integer_both_small(left, right))) return 0;
  return bsts_integer_equals_slow(left, right);
}

BValue bsts_integer_add_slow(BValue left, BValue right);
// (&Integer, &Integer) -> Integer
static inline BValue bsts_integer_add(BValue left, BValue right) {
  int64_t result;
  if (BSTS_LIKELY(bsts_integer_both_small(left, right)) &&
      BSTS_LIKELY(!BSTS_ADD_OVERFLOW((int64_t)(left - 1), (int64_t)right, &result))) {
    return (BValue)result;
  }
  return bsts_integer_add_slow(left, right);
}

// For a small Int n, adding or subtracting 2 from the word 2n + 1 keeps
// the tag and encodes n +/- 1 unless n is already at that end of the range.
// BValue is unsigned, so the word can wrap when crossing zero.
static inline BValue bsts_integer_inc(BValue v) {
  if (BSTS_LIKELY(bsts_integer_is_small(v) && v != (BValue)INT64_MAX)) {
    return v + 2;
  }
  return bsts_integer_add_slow(v, bsts_integer_from_int(1));
}

static inline BValue bsts_integer_dec(BValue v) {
  if (BSTS_LIKELY(bsts_integer_is_small(v) &&
                  v != (UINT64_C(1) << 63) + 1)) {
    return v - 2;
  }
  return bsts_integer_add_slow(v, bsts_integer_from_int(-1));
}

BValue bsts_integer_sub_slow(BValue left, BValue right);
// (&Integer, &Integer) -> Integer
static inline BValue bsts_integer_sub(BValue left, BValue right) {
  int64_t result;
  if (BSTS_LIKELY(bsts_integer_both_small(left, right)) &&
      BSTS_LIKELY(!BSTS_SUB_OVERFLOW((int64_t)left, (int64_t)(right - 1), &result))) {
    return (BValue)result;
  }
  return bsts_integer_sub_slow(left, right);
}

BValue bsts_integer_times_slow(BValue left, BValue right);
// (&Integer, &Integer) -> Integer
static inline BValue bsts_integer_times(BValue left, BValue right) {
  int64_t result;
  // 2a * b is the word of a * b, less its low bit
  if (BSTS_LIKELY(bsts_integer_both_small(left, right)) &&
      BSTS_LIKELY(!BSTS_MUL_OVERFLOW((int64_t)(left - 1), bsts_integer_small_value(right), &result))) {
    return (BValue)(result | 1);
  }
  return bsts_integer_times_slow(left, right);
}
// (&Integer, &Integer) -> Integer
BValue bsts_integer_or(BValue left, BValue right);
// (&Integer, &Integer) -> Integer
BValue bsts_integer_xor(BValue left, BValue right);
// (&Integer, &Integer) -> Integer
BValue bsts_integer_and(BValue l, BValue r);
// (&Integer, &Integer) -> Integer
BValue bsts_integer_shift_left(BValue l, BValue r);
// &Integer -> Integer
BValue bsts_integer_popcount(BValue v);
int bsts_integer_cmp_slow(BValue l, BValue r);
// (&Integer, &Integer) -> int in {-1, 0, 1}
static inline int bsts_integer_cmp(BValue l, BValue r) {
  if (BSTS_LIKELY(bsts_integer_both_small(l, r))) {
    int64_t lw = (int64_t)l;
    int64_t rw = (int64_t)r;
    return (lw > rw) - (lw < rw);
  }
  return bsts_integer_cmp_slow(l, r);
}
// return the negative of this
// Integer -> Integer
BValue bsts_integer_negate(BValue v);
// Integer -> Integer
BValue bsts_integer_not(BValue v);
// &Integer -> String
BValue bsts_integer_to_string(BValue v);
// String -> Option[Integer]
BValue bsts_string_to_integer(BValue v);
// (&Integer, &Integer) -> (Integer, Integer)
// divmod(l, r) == (d, m) <=> l = r * d + m
BValue bsts_integer_div_mod(BValue l, BValue r);
// The two halves of bsts_integer_div_mod. For small Ints they allocate
// nothing.
// (&Integer, &Integer) -> Integer
BValue bsts_integer_div(BValue l, BValue r);
// (&Integer, &Integer) -> Integer
BValue bsts_integer_mod(BValue l, BValue r);
// Integer -> uint64, taking low 64 bits in two's complement for negatives.
uint64_t bsts_integer_to_low_uint64(BValue bint);

// Matchless cursors are opaque. Only CursorZero and successful string
// operations produce positions. Each backend chooses its representation.
// Here CursorZero is the raw word 0 and every other cursor is a UTF-8
// boundary in the same owner. A size_t fits directly in a BValue.
// Keep the owner in scope while using its view, including for inline
// strings. Read all inputs before writing outputs. A miss writes nothing.
typedef enum {
  BSTS_CURSOR_PREFIX,
  BSTS_CURSOR_SUFFIX,
  BSTS_CURSOR_ANYWHERE
} BSTS_Cursor_Anchor;

// Search a non-empty UTF-8 literal in a window of at least n bytes.
// The first byte can only match at a code point boundary.
static inline const char *bsts_cursor_search(const char *bytes, size_t len,
                                             const char *lit, size_t n) {
  if (n == 1) return memchr(bytes, (unsigned char)lit[0], len);
  // A short delimiter often occurs immediately after the prefix. Compare
  // a word inline before entering the library search for later matches.
  size_t count = len - n + 1;
  if (n == 2) {
    if (!memcmp(bytes, lit, 2)) return bytes;
    ++bytes;
    --count;
  }
  while (count) {
    const char *p = memchr(bytes, (unsigned char)lit[0], count);
    if (!p || !memcmp(p + 1, lit + 1, n - 1)) return p;
    count -= (size_t)(p - bytes) + 1;
    bytes = p + 1;
  }
  return NULL;
}

// A literal search with optional anchors. All three lengths are constant
// UTF-8 byte counts (each fits in a signed 32-bit Int). No cursor escapes,
// so take a single view and check the total width once.
#if defined(__clang__) || defined(__GNUC__)
__attribute__((always_inline))
#endif
static inline _Bool bsts_cursor_matches(BValue owner,
                                        const char *prefix, size_t left,
                                        const char *middle, size_t n,
                                        const char *suffix, size_t right,
                                        BValue *before, BValue *after) {
  const size_t min_len = left + n + right;
  BSTS_String_View v;
  if (min_len > BSTS_TINY_STRING_MAX_LEN) {
    // A hit must be a nonempty heap string. No inline buffer or empty
    // string fallback is needed on this path.
    if (BSTS_UNLIKELY(bsts_is_immediate(owner))) return 0;
    const BSTS_String *str = BSTS_CONST_PTR(BSTS_String, owner);
    if (BSTS_UNLIKELY(str->len < min_len)) return 0;
    v.bytes = str->bytes;
    v.len = str->len;
  } else {
    v = bsts_string_view_ref(&owner);
    if (BSTS_UNLIKELY(v.len < min_len)) return 0;
  }
  const size_t stop = v.len - right;
  if (left && memcmp(v.bytes, prefix, left)) return 0;
  if (right && memcmp(v.bytes + stop, suffix, right)) return 0;
  const char *p = v.bytes + left;
  if (n) {
    p = bsts_cursor_search(p, stop - left, middle, n);
    if (!p) return 0;
  }
  // Both boundaries are known UTF-8 boundaries. As in substring, a
  // slice of an immediate is always small enough to be copied.
  const size_t i = (size_t)(p - v.bytes);
  if (before) *before = bsts_string_from_utf8_bytes_static(i - left, v.bytes + left);
  if (after) *after = bsts_string_from_utf8_bytes_static(stop - i - n, p + n);
  return 1;
}

// The generator always supplies a constant anchor. Bounds and success-only
// writes are shared across all three searches. SIZE_MAX means subject end.
static inline _Bool bsts_cursor_find(BSTS_Cursor_Anchor anchor, BValue owner,
                                     size_t from, size_t end, const char *lit,
                                     size_t n, BValue *start, BValue *after) {
  BSTS_String_View v = bsts_string_view_ref(&owner);
  if (end == SIZE_MAX) end = v.len;
  if (end > v.len || from > end || n > end - from) return 0;
  const size_t limit = end - n;
  if (anchor == BSTS_CURSOR_SUFFIX) from = limit;
  if (n && anchor != BSTS_CURSOR_ANYWHERE) {
    if (memcmp(v.bytes + from, lit, n)) return 0;
  } else if (n) {
    const char *p = bsts_cursor_search(v.bytes + from, end - from, lit, n);
    if (!p) return 0;
    from = (size_t)(p - v.bytes);
  }
  if (start) *start = (BValue)from;
  if (after) *after = (BValue)(from + n);
  return 1;
}

static inline _Bool bsts_cursor_next(BValue owner, size_t at, _Bool require_end,
                                     BValue *ch, BValue *end, BValue *tail) {
  BSTS_String_View v = bsts_string_view_ref(&owner);
  if (at >= v.len) return 0;
  // A Char is precisely the tiny string of these UTF-8 bytes.
  const char *p = v.bytes + at;
  const unsigned char c = (unsigned char)*p;
  const size_t left = v.len - at;
  // Keep each load at a constant width, with its bounds check on the
  // same branch. Packing never reads past the last byte of the subject.
  size_t width;
  if (c < 0x80) {
    if (require_end && left != 1) return 0;
    width = 1;
    if (ch) *ch = bsts_tiny_string_from_bytes(1, p);
  } else if (c < 0xe0) {
    if (left < 2 || (require_end && left != 2)) return 0;
    width = 2;
    if (ch) *ch = bsts_tiny_string_from_bytes(2, p);
  } else if (c < 0xf0) {
    if (left < 3 || (require_end && left != 3)) return 0;
    width = 3;
    if (ch) *ch = bsts_tiny_string_from_bytes(3, p);
  } else {
    if (left < 4 || (require_end && left != 4)) return 0;
    width = 4;
    if (ch) *ch = bsts_tiny_string_from_bytes(4, p);
  }
  if (end) *end = (BValue)(at + width);
  if (tail) *tail = bsts_string_from_utf8_bytes_static(left - width, p + width);
  return 1;
}

// Integer -> Float64 using round-to-nearest, ties-to-even semantics.
double bsts_integer_to_double(BValue bint);
// Integral finite Float64 -> Integer.
BValue bsts_integral_float64_to_integer(double d);
// Round finite Float64 to the nearest integer with ties to even.
double bsts_round_ties_even(double d);

// Array and Bytes lengths fit in an Int64. Use this check before
// indexing their visible data, including for a slice.
// True when 0 <= idx < len. One unsigned compare covers both bounds because
// a negative idx becomes a value above any valid length.
static inline _Bool bsts_index_in_range(int64_t idx, size_t len) {
  return (uint64_t)idx < (uint64_t)len;
}

// The layout of an Array value: `len` items starting at `data`.
//
// This layout is part of the runtime's interface. Generated code and other
// externals may read both fields, so that a loop over an array can be
// compiled to a loop over `data`. They may rely on the following.
//
//   - data[0] through data[len - 1] are the items in index order. They are
//     never written once Bosatsu code can see the array.
//   - When len is zero, data is not read and may be NULL.
//   - A slice is another header whose data points into the same storage.
//     So data is not always the start of an allocation. The collector has
//     to follow a pointer into the middle of one, and what that asks of the
//     runtime and of an external is under "Pointers into the middle of an
//     allocation" below.
//
// The header is two words, the collector's smallest cell.
typedef struct {
  const BValue* data;
  size_t len;
} BSTS_Array;

_Static_assert(sizeof(BSTS_Array) == 2 * sizeof(BValue), "an Array header must stay two words");

// The longest array whose storage, with the collector's padding, has a size
// that fits in ptrdiff_t.
#define BSTS_ARRAY_MAX_LEN ((size_t)(PTRDIFF_MAX / sizeof(BValue)) - 1)

// Allocate scanned storage for len BValues, or return NULL for zero.
// An unsupported length or allocation failure aborts with a diagnostic
// naming operation. Initialize every slot before publishing the array.
// For Float64 elements use bsts_float64_from_double and
// bsts_float64_to_double on individual BValues. Accessing these slots
// through a double pointer violates C's aliasing rules.
BValue* bsts_array_alloc_data(const char* operation, size_t len);

// Share len initialized items without copying. Use storage from the
// allocator above, a slice of it or static storage visible to the collector.
// The items must stay alive and immutable for the lifetime of the Array.
// Empty arrays keep no pointer. An invalid length or missing data aborts.
BValue bsts_array_wrap(const BValue* data, size_t len);

// A Bytes value has one of two forms.
//
//   - An immediate, for at most BSTS_TINY_BYTES_MAX_LEN bytes. It has the
//     encoding of a tiny String (BSTS_TINY_STRING_LITERAL). The low
//     byte holds the tag and length. The bytes follow in memory order.
//     A short slice needs no allocation, and a tiny String and its
//     UTF-8 bytes are the same word.
//   - A pointer to a BSTS_Bytes: `len` bytes starting at `data`. This is the
//     layout of an Array with one-byte items. As for BSTS_Array,
//     the bytes are never written once Bosatsu code can see the value, data
//     may be NULL when len is zero, and a slice points into the storage of
//     the value it came from. A Bytes made from a String points into that
//     String's storage.
//
// Both forms are part of the runtime's interface. Every Bytes the runtime
// builds that fits an immediate is one. A reader does not rely on that,
// since a BSTS_Bytes written by hand can be any length: it takes the bytes
// with bsts_bytes_view, or tests bsts_is_immediate as that does.
#define BSTS_TINY_BYTES_MAX_LEN BSTS_TINY_STRING_MAX_LEN

typedef struct {
  const uint8_t* data;
  size_t len;
} BSTS_Bytes;

_Static_assert(sizeof(BSTS_Bytes) == 2 * sizeof(BValue), "a Bytes header must stay two words");

// A tiny Bytes borrows the representation of a BValue. Reading an
// arbitrary object's bytes this way requires a character type in C11.
_Static_assert(_Generic((uint8_t)0, unsigned char: 1, default: 0),
               "Bosatsu requires uint8_t to be unsigned char");

// The bytes of a value in either form. For an immediate, data points into
// the word at `value_ref`. It is good only while that word stays where it is
// and unchanged, so it must not be kept in anything that outlives the
// variable: copy the bytes, or keep the BValue and take the view again.
static inline BSTS_Bytes bsts_bytes_view(const BValue* value_ref) {
  BValue value = *value_ref;
  if (bsts_is_immediate(value)) {
    BSTS_Bytes view;
    view.data = (const uint8_t*)bsts_tiny_string_data_ptr(value_ref);
    view.len = bsts_tiny_string_len(value);
    return view;
  }
  return *BSTS_CONST_PTR(BSTS_Bytes, value);
}

// Whether the `width` bytes that start at `idx` are all among `len` bytes.
// Written so that nothing overflows for any idx.
static inline _Bool bsts_width_in_range(int64_t idx, size_t len, size_t width) {
  return idx >= 0 && len >= width && (uint64_t)idx <= (uint64_t)(len - width);
}

// These loads require 2, 4 or 8 readable bytes. Check the visible length
// with bsts_width_in_range before forming the pointer into a Bytes view.
// Shifting individual bytes works at any alignment on either byte order.
// Compilers can use one load with a byte swap when the orders differ.
static inline uint16_t bsts_load_le16(const uint8_t* p) {
  return (uint16_t)(p[0] | ((uint16_t)p[1] << 8));
}

static inline uint16_t bsts_load_be16(const uint8_t* p) {
  return (uint16_t)(p[1] | ((uint16_t)p[0] << 8));
}

static inline uint32_t bsts_load_le32(const uint8_t* p) {
  return (uint32_t)bsts_load_le16(p) | ((uint32_t)bsts_load_le16(p + 2) << 16);
}

static inline uint32_t bsts_load_be32(const uint8_t* p) {
  return (uint32_t)bsts_load_be16(p + 2) | ((uint32_t)bsts_load_be16(p) << 16);
}

static inline uint64_t bsts_load_le64(const uint8_t* p) {
  return (uint64_t)bsts_load_le32(p) | ((uint64_t)bsts_load_le32(p + 4) << 32);
}

static inline uint64_t bsts_load_be64(const uint8_t* p) {
  return (uint64_t)bsts_load_be32(p + 4) | ((uint64_t)bsts_load_be32(p) << 32);
}

// Storage for `len` bytes, or NULL when `len` is zero. A length the address
// space cannot hold, or a failed allocation, prints a message and aborts.
uint8_t* bsts_bytes_alloc_data(size_t len);
// A Bytes of the `len` bytes at `data`. At most BSTS_TINY_BYTES_MAX_LEN
// bytes are copied into an immediate. More are shared: `data` must stay
// valid, where the collector can see it or in static data, and must not be
// written again.
BValue bsts_bytes_wrap(const uint8_t* data, size_t len);
BValue bsts_bytes_empty(void);

// Int64 values are stored by packing signed two's-complement bits into the
// BValue word.
static inline BValue bsts_int64_from_bits(uint64_t bits) {
  return (BValue)bits;
}
static inline uint64_t bsts_int64_to_bits(BValue v) {
  return (uint64_t)v;
}
// Reinterpret bits between signed/unsigned 64-bit forms. These are not
// numeric conversions; keep exact two's-complement payload bits.
static inline BValue bsts_int64_from_int64(int64_t value) {
  union {
    int64_t i;
    uint64_t u;
  } conv;
  conv.i = value;
  return bsts_int64_from_bits(conv.u);
}
static inline int64_t bsts_int64_to_int64(BValue v) {
  union {
    int64_t i;
    uint64_t u;
  } conv;
  conv.u = bsts_int64_to_bits(v);
  return conv.i;
}

// Float64 values are stored by packing IEEE754 bits into the BValue word.
#define BSTS_FLOAT64_SIGN_MASK UINT64_C(0x8000000000000000)
#define BSTS_FLOAT64_EXP_MASK UINT64_C(0x7ff0000000000000)
#define BSTS_FLOAT64_FRAC_MASK UINT64_C(0x000fffffffffffff)

static inline BValue bsts_float64_from_bits(uint64_t bits) {
  return (BValue)bits;
}
static inline uint64_t bsts_float64_to_bits(BValue v) {
  return (uint64_t)v;
}
// Reinterpret IEEE754 bits between double and BValue storage. Do not replace
// these with casts such as (double)v or (uint64_t)d, which perform numeric
// conversion instead of preserving the exact bit pattern.
static inline BValue bsts_float64_from_double(double d) {
  union {
    double d;
    uint64_t u;
  } conv;
  conv.d = d;
  return bsts_float64_from_bits(conv.u);
}
static inline double bsts_float64_to_double(BValue v) {
  union {
    double d;
    uint64_t u;
  } conv;
  conv.u = bsts_float64_to_bits(v);
  return conv.d;
}
// The order of Float64: every NaN equals every NaN and is below every
// number, and -0.0 equals 0.0. These compare the doubles and not their bits.
// A C compiler then keeps the operands in float registers, and when one side
// is a constant it folds that side's NaN test away: x > 4.0 is one compare.
// Each NaN test reads `x != x`, which -ffast-math would delete, so generated
// code and this runtime are never built with it.
static inline _Bool bsts_float64_equals(BValue left, BValue right) {
  double l = bsts_float64_to_double(left);
  double r = bsts_float64_to_double(right);
  return (l == r) || ((l != l) && (r != r));
}
static inline _Bool bsts_float64_lt(BValue left, BValue right) {
  double l = bsts_float64_to_double(left);
  double r = bsts_float64_to_double(right);
  return (l < r) || ((l != l) && (r == r));
}
static inline _Bool bsts_float64_gt(BValue left, BValue right) {
  return bsts_float64_lt(right, left);
}
static inline _Bool bsts_float64_lte(BValue left, BValue right) {
  return !bsts_float64_lt(right, left);
}
static inline _Bool bsts_float64_gte(BValue left, BValue right) {
  return !bsts_float64_lt(left, right);
}
// Negative, zero or positive as left is below, equal to or above right.
static inline int bsts_float64_cmp_total(BValue left, BValue right) {
  return (int)bsts_float64_lt(right, left) - (int)bsts_float64_lt(left, right);
}

// Wrap non-GC (e.g. malloc-backed) payload data with a finalizer callback.
// The non-NULL callback receives the same payload passed to alloc_external
// and returned by get_external. The collector owns the wrapper.
// For GC-managed payloads with no finalizer, use BSTS_VALUE_FROM_PTR/BSTS_PTR directly.
BValue alloc_external(void* data, BSTS_FreeFn free_fn);
// Unwrap payloads created by alloc_external.
void* get_external(BValue v);

// Function values.
//
// Every function value points to a BSTS_Closure. A capturing function
// takes the captured values (slots) as its first argument. A function
// without captures has zero slots and can share a static object across
// all uses, even when the caller stores it for later.
//
// The function is stored without its type, since closures of every arity
// share this layout. It is always called through the type it was given:
// BClosureN when there are slots, BPureFnN when there are none.
typedef void (*BSTS_AnyFn)(void);
typedef struct BSTS_Closure {
  BSTS_AnyFn fn;
  size_t slot_len;
  BValue slots[];
} BSTS_Closure;

_Static_assert(offsetof(BSTS_Closure, slots) == 2 * sizeof(BValue),
               "closure slots must start after two words");

// Initializer for a static const BSTS_Closure. Check the calling convention
// before erasing the type. Pass the object's address via BSTS_VALUE_FROM_PTR.
#define BSTS_STATIC_FN_INIT(arity, function) \
  { .fn = (BSTS_AnyFn)_Generic((function), BPureFn##arity: (function)), .slot_len = 0 }

// Allocate zeroed storage for a positive number of captures. Keep the
// header stores in the caller so it can propagate the target into a loop.
// The entry and calling convention stay fixed for the life of the value.
BSTS_Closure* bsts_closure_storage(size_t slot_len);

static inline BSTS_Closure* bsts_new_closure(size_t slot_len, BSTS_AnyFn fn) {
  BSTS_Closure* closure = bsts_closure_storage(slot_len);
  closure->fn = fn;
  closure->slot_len = slot_len;
  return closure;
}

#define BSTS_NEW_CLOSURE(arity, count, function) \
  bsts_new_closure((count), (BSTS_AnyFn)_Generic((function), BClosure##arity: (function)))

// Keep only the dispatch information in a loop. A NULL slots pointer
// selects BPureFnN. Captures still live in the original closure.
typedef struct {
  BSTS_AnyFn fn;
  BValue* slots;
} BSTS_Call;

// For speed, not correctness: where this is followed by a loop, call it
// before the first call the compiler cannot see into, such as an allocation.
// An external defined inline in a header is compiled into its callers, and a
// caller has often just created the closure it passes. The compiler then
// knows what the caller stored in the header, takes the target from there,
// and inlines the closure's code into the loop. After an opaque call it has
// to read the header back from memory, and the loop makes an indirect call
// for each item.
static inline BSTS_Call bsts_prepare_call(BValue value) {
  const BSTS_Closure* closure = BSTS_CONST_PTR(BSTS_Closure, value);
  BValue* slots = closure->slot_len == 0 ? NULL : BSTS_PTR(BSTS_Closure, value)->slots;
  return (BSTS_Call){ closure->fn, slots };
}

// A new closure with slot_len > 0 slots, returned as its slots, which the
// caller then fills in: they are all zero until it does. Use
// bsts_closure_from_slots for the closure's value.
BValue* bsts_closure_alloc(size_t slot_len, BSTS_AnyFn fn);
// For externals that only know the function pointer at runtime.
BValue bsts_boxed_fn_alloc(BSTS_AnyFn fn);

// The runtime uses per-thread free lists for small scanned allocations,
// including structs, closures and Array, Bytes and shared String headers.
// Every thread using the runtime should release its lists when it stops
// allocating, before it unregisters with the collector. The list heads are
// held in memory the collector never frees by itself. The cells still on
// them are collected afterwards. Calling this more than once, or on a
// thread that allocated nothing, does nothing.
void bsts_cell_lists_release(void);

// Given the slots variable return the closure fn value
static inline BValue bsts_closure_from_slots(BValue* slots) {
  return (BValue)((uintptr_t)slots - offsetof(BSTS_Closure, slots));
}

// The typed constructors and callers for each arity:
// alloc_structN, alloc_enumN, alloc_taglessN, alloc_closureN,
// alloc_closureN_slots, alloc_boxed_pure_fnN, call_preparedN and call_fnN.
#include "bosatsu_decls_generated.h"

// Option and List are tagless enums. These name their two variants for
// hand-written externals.
static inline BValue bsts_option_none(void) {
  return alloc_enum0(0);
}
static inline BValue bsts_option_some(BValue value) {
  return alloc_tagless1(value);
}
static inline _Bool bsts_option_is_some(BValue option) {
  return bsts_is_tagless_boxed(option);
}
// Only for a Some.
static inline BValue bsts_option_get(BValue some) {
  return get_tagless_index(some, 0);
}

static inline BValue bsts_list_empty(void) {
  return alloc_enum0(0);
}
static inline BValue bsts_list_cons(BValue head, BValue tail) {
  return alloc_tagless2(head, tail);
}
static inline _Bool bsts_list_is_empty(BValue list) {
  return !bsts_is_tagless_boxed(list);
}
// Only for a non-empty list.
static inline BValue bsts_list_head(BValue list) {
  return get_tagless_index(list, 0);
}
// Only for a non-empty list.
static inline BValue bsts_list_tail(BValue list) {
  return get_tagless_index(list, 1);
}

// Bool is False, True: 0 and 1.
static inline BValue bsts_bool(_Bool value) {
  return bsts_tag_value(value ? 1 : 0);
}
static inline _Bool bsts_bool_value(BValue value) {
  return value != 0;
}

// Comparison is LT, EQ, GT: 0, 1 and 2. cmp is negative, zero or positive.
static inline BValue bsts_comparison_from_int(int cmp) {
  return bsts_tag_value((ENUM_TAG)((cmp > 0) - (cmp < 0) + 1));
}

// The size to ask the collector for a buffer whose length varies: string
// bytes, array elements, the words of an integer. Such buffers are walked
// with pointers, and a loop can be left holding only the pointer just past
// the end of one, which the collector must still see as pointing into it.
// The collector's default build pads every object by a byte for this. That
// rounds a cell of two words up to four, so the collector built with
// Bosatsu leaves the padding out (DONT_ADD_BYTE_AT_END), and the buffers
// ask for the byte here. The fixed cells (structs, enum variants, closures)
// are only read at constant offsets, and need none. An external that
// allocates a buffer of its own from the collector should use this too.
#define BSTS_BUFFER_BYTES(bytes) ((size_t)(bytes) + 1)

// GC_malloc_atomic is only for such buffers, and only when what they hold is
// bytes or words and never a pointer. The collector does not look inside an
// atomic allocation, so a pointer stored in one does not keep what it points
// to alive. A struct that holds a pointer, such as the header of a String or
// of a Bytes that shares another value's buffer, needs scanned storage
// from the runtime's cell allocator or GC_malloc.

// Pointers into the middle of an allocation.
//
// A pointer kept in a heap cell does not have to be the start of the
// allocation it keeps alive. The header of an Array or Bytes slice points at
// the slice's first item, and a Bytes made from a String points at the
// String's bytes, so no header needs a second field for an offset. The
// collector follows such a pointer only in its ALL_INTERIOR_POINTERS mode.
// That is the default of its own builds, and BSTS_GC_INIT turns it on for
// any other build. The runtime does not work without it, so:
//   - Nothing turns the mode off (GC_set_all_interior_pointers(0)).
//   - Storage that another value may point into comes from GC_malloc,
//     GC_malloc_many or GC_malloc_atomic. The ignore_off_page allocators are not
//     used: they need a pointer into the first block of the storage to stay
//     alive, and a slice of its end keeps none.
//   - A header points at an item it reads. A value with no items keeps NULL
//     or a static, never the address just past the last item of a buffer,
//     which the collector may take for the next allocation.

// Starts the collector, configured for Bosatsu programs. A main calls this
// in place of GC_init, before anything allocates.
void BSTS_GC_INIT(void);

// should be called in main before accessing any BValue top level functions
void init_statics(void);

// should be called immediately before returning.
void free_statics(void);

// This should only be called immediately on allocated values
// on top level allocations that are made
void free_on_close(BValue v);

// Top level values are built on first use and cached in a static, which
// starts as BSTS_TOP_LEVEL_UNINIT. No sentinel is free: an Int64 or a
// Float64 is its raw bits, so every word is a value of some type. This one
// is chosen to be a value that is very unlikely to be computed:
//   - as a Float64 it is a negative signalling NaN with an arbitrary
//     payload. Arithmetic only makes quiet NaNs.
//   - as an Int64 it is an arbitrary number near -3.2e15.
//   - its low bits are 10, which no pointer, enum, Int, Char, String or
//     function value has.
// A top level value that is this exact word is still correct: it is just
// rebuilt on each read.
#define BSTS_TOP_LEVEL_UNINIT ((BValue)UINT64_C(0xFFF4A7C15E9B3D62))

BValue bsts_read_or_build_slow(_Atomic BValue* target, BConstruct cons);

// Read the cached top level value, building it on first use. This may build
// twice when threads race, which is safe: Bosatsu values are pure, so a
// second build only makes garbage.
static inline BValue bsts_read_or_build(_Atomic BValue* target, BConstruct cons) {
  BValue result = atomic_load_explicit(target, memory_order_acquire);
  if (BSTS_LIKELY(result != BSTS_TOP_LEVEL_UNINIT)) return result;
  return bsts_read_or_build_slow(target, cons);
}

typedef struct BSTS_Test_Result {
  char* package_name;
  int passes;
  int fails;
  uint64_t elapsed_nanos;
} BSTS_Test_Result;

// This is the constructor to get a Test value for the given package name
// and print to stdout
_Bool bsts_test_argv_has_quiet(int argc, char** argv);
BSTS_Test_Result bsts_test_run(
    char* package_name,
    BConstruct test_value,
    _Bool quiet
);
BSTS_Test_Result bsts_test_run_prog(
    char* package_name,
    BConstruct test_value,
    _Bool quiet
);
int bsts_test_result_print_summary(int count, BSTS_Test_Result* results);

#endif
