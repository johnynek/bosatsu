#include "bosatsu_runtime.h"
#include "bosatsu_ext_Bosatsu_l_Prog.h"
#include "bosatsu_utf8_internal.h"

#include <stdatomic.h>
#include <stdlib.h>
#include <string.h>
#include <stdio.h>
#include <limits.h>
#include <math.h>
#include <time.h>
#include "gc.h"

#include <assert.h>

_Static_assert(sizeof(void*) == 8, "Bosatsu runtime currently requires 64-bit pointers");
_Static_assert(sizeof(uintptr_t) == 8, "Bosatsu runtime assumes 64-bit uintptr_t");
_Static_assert(sizeof(size_t) == 8, "Bosatsu runtime assumes 64-bit size_t");
_Static_assert(sizeof(BSTS_String) == 24, "BSTS_String should remain 24 bytes on 64-bit platforms");
_Static_assert(BSTS_SMALL_INT_PAYLOAD_BITS == 63, "small-int payload bits must remain 63");

/*
There are a few kinds of values:

1. generic pure values: enum0 values, characters, small strings that can fit into 63 bits.
2. pointers to gc'ed values

to distinguish these cases we allocate pointers such that they are aligned to at least 4 byte
boundaries:
  a. ends with 01: pure value
  b. ends with 00: gc pointer.

Integer-specific helpers additionally treat any odd BValue as a small Int. This is
safe because integer operations are type-directed.

when it comes to functions there are two types, PureFn and closures. We have to box
  pointers to them, but when we know we have a global PureFn we can directly call it.
  if we have a static boxed value, it ends in 1, else 0.

Nat-like values are represented by positive integers encoded as PURE_VALUE such that
NAT(x) = (x << 2) | 1, since we don't have enough time to increment through 2^{62} values
this is a safe encoding.

Char values are stored as tiny UTF-8 strings (1..4 bytes) in type-directed contexts.

String values are either pointers to BSTS_String objects or tiny strings packed
directly into the BValue word in type-directed contexts.

Integer values are either odd immediates (signed values packed into 63 payload bits),
or gced big integers
*/
#define TAG_MASK ((uintptr_t)0x3)
#define PURE_VALUE_TAG ((uintptr_t)0x1)
#define POINTER_TAG ((uintptr_t)0x0)

#define TINY_STRING_TAG PURE_VALUE_TAG
#define TINY_STRING_LEN_SHIFT ((uintptr_t)2)
#define TINY_STRING_LEN_MASK ((uintptr_t)0x7)
#define TINY_STRING_MAX_LEN BSTS_TINY_STRING_MAX_LEN
#define MEDIUM_STRING_MAX_LEN ((size_t)16)
#define BSTS_STRING_LEN_LIMIT BSTS_STRING_INLINE16_FLAG

static inline _Bool bsts_is_tiny_string(BValue value) {
  return (value & TAG_MASK) == TINY_STRING_TAG;
}

static inline const char* bsts_tiny_string_data_ptr(const BValue* value_ref) {
  return ((const char*)(const void*)value_ref) + 1;
}

static inline void bsts_abort_string_len_too_large(size_t len, const char* fn_name) {
  if (len >= BSTS_STRING_LEN_LIMIT) {
    fprintf(stderr, "%s: string length %zu exceeds supported max (%zu)\n",
            fn_name,
            len,
            (size_t)(BSTS_STRING_LEN_LIMIT - 1));
    abort();
  }
}

#define IS_POINTER(value) ((((value) & TAG_MASK)) == POINTER_TAG)

#define DEFINE_BSTS_OBJ(name, fields) \
    struct name { \
      fields \
    }; \
    typedef struct name name

#define DEFINE_BSTS_ENUM(name, fields) DEFINE_BSTS_OBJ(name, ENUM_TAG tag; int32_t pad; fields)

DEFINE_BSTS_OBJ(BSTS_OBJ,);

// Round finite Float64 to the nearest integer using IEEE-754 ties-to-even.
// This matches the reference semantics used elsewhere in Bosatsu:
//   * Scala/JVM: java.lang.Math.rint
//   * Python backend/tests: round(x) on binary floats
// Callers screen out NaN and infinities before reaching this helper.
double bsts_round_ties_even(double d) {
  uint64_t bits = bsts_float64_to_bits(bsts_float64_from_double(d));
  uint64_t abs_bits = bits & ~BSTS_FLOAT64_SIGN_MASK;

  // All finite Float64 values with magnitude >= 2^52 are already integral.
  if (abs_bits >= UINT64_C(0x4330000000000000)) {
    return d;
  }

  // Preserve the sign of zero for magnitudes that round to 0.
  if (abs_bits < UINT64_C(0x3fe0000000000000)) {
    return bsts_float64_to_double(
        bsts_float64_from_bits(bits & BSTS_FLOAT64_SIGN_MASK));
  }

  // Handle [0.5, 1.0) separately so exact 0.5 ties round to signed zero.
  if (abs_bits < UINT64_C(0x3ff0000000000000)) {
    if (abs_bits == UINT64_C(0x3fe0000000000000)) {
      return bsts_float64_to_double(
          bsts_float64_from_bits(bits & BSTS_FLOAT64_SIGN_MASK));
    }
    return (bits & BSTS_FLOAT64_SIGN_MASK) ? -1.0 : 1.0;
  }

  int exponent = (int)((abs_bits & BSTS_FLOAT64_EXP_MASK) >> 52) - 1023;
  int fractional_bits = 52 - exponent;
  uint64_t significand = (UINT64_C(1) << 52) | (abs_bits & BSTS_FLOAT64_FRAC_MASK);
  uint64_t fractional_mask = (UINT64_C(1) << fractional_bits) - 1;
  uint64_t fractional = significand & fractional_mask;

  if (fractional == 0) {
    return d;
  }

  uint64_t integer = significand >> fractional_bits;
  uint64_t half = UINT64_C(1) << (fractional_bits - 1);
  if ((fractional > half) || ((fractional == half) && (integer & UINT64_C(1)))) {
    integer += 1;
  }

  double rounded = (double)integer;
  return (bits & BSTS_FLOAT64_SIGN_MASK) ? -rounded : rounded;
}

// The fixed layout cells (structs, enum variants and closures) are most of
// what a program allocates, so each thread keeps its own lists of free
// cells, one list for each width in words, and takes a cell from the head
// of a list without calling the collector. A list is refilled a block at a
// time with GC_malloc_many, which hands back zeroed cells linked through
// their first word.
//
// A list belongs to one thread, and nothing else reads or writes it: there
// is no lock and nothing atomic on this path. The collector only reads the
// lists, with the world stopped.
//
// The collector does not scan thread-local variables. So the list heads
// live in a block from GC_malloc_uncollectable, which the collector treats
// as a root: it finds the parked cells through the block, following the
// links, and keeps the block until bsts_cell_lists_release frees it. The
// thread-local variable only tells the thread where its block is.
//
// A cell wider than the lists cover, or narrower than a word, comes from
// GC_malloc.
#define BSTS_CELL_LIST_COUNT 17

#if defined(__GNUC__) || defined(__clang__)
#define BSTS_COLD __attribute__((noinline, cold))
#else
#define BSTS_COLD
#endif

static _Thread_local void** bsts_cell_lists = NULL;

static BSTS_COLD void* bsts_alloc_cell_slow(size_t size, size_t words, const char* fn_name) {
    void* cell;
    if (words == 0 || words >= BSTS_CELL_LIST_COUNT) {
        // No list holds these, and GC_malloc_many does not take a request
        // for no bytes as GC_malloc does.
        cell = GC_malloc(size);
    }
    else {
        // The collector may run inside either call below, and with it
        // finalizers on this thread, which may allocate cells themselves.
        void** lists = bsts_cell_lists;
        if (lists == NULL) {
            // zeroed, so every list starts empty
            void** fresh = GC_malloc_uncollectable(BSTS_CELL_LIST_COUNT * sizeof(void*));
            if (fresh == NULL) {
                perror(fn_name);
                abort();
            }
            lists = bsts_cell_lists;
            if (lists == NULL) {
                lists = fresh;
                bsts_cell_lists = lists;
            }
            else {
                // a finalizer made this thread's block first: keep that one
                GC_free(fresh);
            }
        }
        // A finalizer that refilled this very list leaves cells on it that
        // the store below drops. They are collected like any other cell
        // nothing refers to.
        cell = GC_malloc_many(words * sizeof(BValue));
        if (cell != NULL) {
            lists[words] = GC_NEXT(cell);
            GC_NEXT(cell) = NULL;
        }
    }
    if (cell == NULL) {
        perror(fn_name);
        abort();
    }
    return cell;
}

// Allocate one of the fixed layout cells (a struct, an enum variant or a
// closure). The request is for exactly `size` bytes, and must be: when the
// collector pads its objects (see BSTS_BUFFER_BYTES) it takes the padding
// from the request, and does not scan the last word of an object for
// pointers, so every word we store into has to be within the size asked for.
// A list holds cells that were asked for at exactly its width, for the same
// reason: a size that is not a whole number of words is rounded up to one.
// The cell comes back zeroed, as GC_malloc returns it.
static inline void* bsts_alloc_cell(size_t size, const char* fn_name) {
    size_t words = (size + sizeof(BValue) - 1) / sizeof(BValue);
    void** lists = bsts_cell_lists;
    if (BSTS_LIKELY(lists != NULL) && BSTS_LIKELY(words < BSTS_CELL_LIST_COUNT)) {
        void* cell = lists[words];
        if (BSTS_LIKELY(cell != NULL)) {
            lists[words] = GC_NEXT(cell);
            // the link was the only word that was not zero
            GC_NEXT(cell) = NULL;
            return cell;
        }
    }
    return bsts_alloc_cell_slow(size, words, fn_name);
}

void bsts_cell_lists_release(void) {
    void** lists = bsts_cell_lists;
    if (lists != NULL) {
        bsts_cell_lists = NULL;
        GC_free(lists);
    }
}

// Closures: see BSTS_Closure in bosatsu_runtime.h
BValue* bsts_closure_alloc(size_t slot_len, BSTS_AnyFn fn) {
#if defined(BSTS_RUNTIME_DEBUG_CHECKS)
    if (slot_len == 0) {
        fprintf(stderr, "bsts_closure_alloc: a closure has at least one slot; use bsts_boxed_pure_fn for a function that captures nothing\n");
        abort();
    }
#endif
    BSTS_Closure* rc = bsts_alloc_cell(
        sizeof(BSTS_Closure) + slot_len * sizeof(BValue),
        "GC_malloc failure in bsts_closure_alloc");
    rc->fn = fn;
    rc->slot_len = slot_len;
    return rc->slots;
}

BValue bsts_boxed_fn_alloc(BSTS_AnyFn fn) {
    BSTS_Closure* rc = bsts_alloc_cell(
        sizeof(BSTS_Closure),
        "GC_malloc failure in bsts_boxed_fn_alloc");
    rc->fn = fn;
    rc->slot_len = 0;
    return BSTS_VALUE_FROM_PTR(rc);
}

// ENUM0 can always be encoded into a BValue, but we define it to
// be able to get sizeof() to skip the header
DEFINE_BSTS_ENUM(Enum0,);
// get_variant and get_enum_index in bosatsu_runtime.h rely on this layout:
// the tag is at the start, and the fields follow one BValue later.
_Static_assert(sizeof(Enum0) == sizeof(BValue), "an enum's tag word must be one BValue wide");
_Static_assert(offsetof(Enum0, tag) == 0, "an enum's tag must be at the start of the object");

#include "bosatsu_generated.h"

DEFINE_BSTS_OBJ(BSTS_External, void* external;);
DEFINE_BSTS_OBJ(BSTS_Integer, size_t len; _Bool sign; uint32_t words[];);

typedef struct {
    size_t len;
    _Bool sign;
    uint32_t* words;
} BSTS_Int_Operand;

#define BSTS_STACK_WORD_BUFFER_MAX 8U

typedef struct {
    uint32_t* words;
    _Bool heap_allocated;
    uint32_t stack[BSTS_STACK_WORD_BUFFER_MAX];
} BSTS_Word_Buffer;

// Helper macros and functions
#define IS_SMALL(v) (((v) & (BValue)((uintptr_t)0x1)) == (BValue)((uintptr_t)0x1))
#define GET_BIG_INT(v) BSTS_PTR(BSTS_Integer, (v))

static inline int64_t bsts_small_int_decode(BValue value) {
  return ((int64_t)value) >> 1;
}

static inline _Bool bsts_small_int_fits_int64(int64_t value) {
  return (value >= BSTS_SMALL_INT_MIN) && (value <= BSTS_SMALL_INT_MAX);
}

static inline BValue bsts_small_int_from_int64_unchecked(int64_t value) {
  return (BValue)((((uint64_t)value) << 1) | PURE_VALUE_TAG);
}

static inline BValue bsts_small_int_from_int64_maybe(int64_t value) {
  if (!bsts_small_int_fits_int64(value)) return BSTS_BVALUE_NULL;
  return bsts_small_int_from_int64_unchecked(value);
}

#if defined(__SIZEOF_INT128__)
static inline __int128 bsts_bigint_to_i128(const BSTS_Integer* integer) {
  unsigned __int128 magnitude = (unsigned __int128)integer->words[0];
  if (integer->len > 1U) {
    magnitude |= ((unsigned __int128)integer->words[1]) << 32;
  }
  return integer->sign ? -(__int128)magnitude : (__int128)magnitude;
}

static BValue bsts_integer_from_i128(__int128 value) {
  if ((value >= (__int128)BSTS_SMALL_INT_MIN) && (value <= (__int128)BSTS_SMALL_INT_MAX)) {
    return bsts_small_int_from_int64_unchecked((int64_t)value);
  }

  unsigned __int128 magnitude = (value < 0) ? (unsigned __int128)(-value) : (unsigned __int128)value;
  uint32_t words[4] = { 0U, 0U, 0U, 0U };
  size_t size = 0U;
  while (magnitude != 0U) {
    words[size++] = (uint32_t)(magnitude & UINT32_C(0xffffffff));
    magnitude >>= 32;
  }
  if (size == 0U) {
    words[0] = 0U;
    size = 1U;
  }
  return bsts_integer_from_words_copy(value >= 0, size, words);
}
#endif

static inline uint64_t bsts_abs_i64(int64_t value) {
  if (value >= 0) return (uint64_t)value;
  uint64_t abs_value = (uint64_t)(-(value + 1));
  return abs_value + UINT64_C(1);
}

static inline size_t bsts_u64_to_words(uint64_t magnitude, uint32_t* words) {
  words[0] = (uint32_t)(magnitude & UINT32_C(0xffffffff));
  words[1] = (uint32_t)((magnitude >> 32) & UINT32_C(0xffffffff));
  return (words[1] == 0U) ? 1U : 2U;
}

static inline size_t bsts_small_twos_word_len(int64_t value) {
  return (bsts_abs_i64(value) >> 32) == 0U ? 1U : 2U;
}

static void bsts_word_buffer_init(BSTS_Word_Buffer* buffer, size_t len, _Bool zero_init, const char* context) {
  buffer->heap_allocated = 0;
  if (len <= BSTS_STACK_WORD_BUFFER_MAX) {
    buffer->words = buffer->stack;
  } else {
    buffer->words = (uint32_t*)malloc(len * sizeof(uint32_t));
    if (buffer->words == NULL) {
      perror(context);
      abort();
    }
    buffer->heap_allocated = 1;
  }

  if (zero_init) {
    memset(buffer->words, 0, len * sizeof(uint32_t));
  }
}

static void bsts_word_buffer_release(BSTS_Word_Buffer* buffer) {
  if (buffer->heap_allocated) {
    free(buffer->words);
  }
}

#if defined(__clang__) || defined(__GNUC__)
static inline uint32_t bsts_popcount_u32(uint32_t value) {
  return (uint32_t)__builtin_popcount(value);
}

static inline uint32_t bsts_popcount_u64(uint64_t value) {
  return (uint32_t)__builtin_popcountll(value);
}
#else
static inline uint32_t bsts_popcount_u32(uint32_t value) {
  uint32_t count = 0U;
  while (value != 0U) {
    value &= (value - 1U);
    count += 1U;
  }
  return count;
}

static inline uint32_t bsts_popcount_u64(uint64_t value) {
  uint32_t count = 0U;
  while (value != 0U) {
    value &= (value - 1U);
    count += 1U;
  }
  return count;
}
#endif

#define GET_SMALL_INT(v) bsts_small_int_decode((v))

void bsts_load_op_from_small(int64_t value, uint32_t* words, BSTS_Int_Operand* op) {
    op->sign = value < 0;
    op->words = words;
    op->len = bsts_u64_to_words(bsts_abs_i64(value), words);
}
 
void bsts_integer_load_op(BValue v, uint32_t* buffer, BSTS_Int_Operand* operand) {
    // Convert l to BSTS_Int_Operand
    if (IS_SMALL(v)) {
        bsts_load_op_from_small(GET_SMALL_INT(v), buffer, operand);
    } else {
        BSTS_Integer* l_big = GET_BIG_INT(v);
        operand->sign = l_big->sign;
        operand->len = l_big->len;
        operand->words = l_big->words;
    }
}

// A general structure for a reference counted memory block
// it is always allocated with len BValue array immediately after
typedef struct _Node {
  BSTS_OBJ* value;
  struct _Node* next;
} Node;

typedef struct Stack {
  Node* head;
} Stack;

static _Atomic Stack statics;

static void push(BSTS_OBJ* static_value) {
  // TODO what if this malloc fails
  Node* node = GC_malloc_uncollectable(sizeof(Node));
  node->value = static_value;

  Stack current;
  Stack next;
  do {
    current = atomic_load(&statics);
    node->next = current.head; //step 2
    next.head = node; //local change of head
  } while(!atomic_compare_exchange_weak(&statics, &current, next));
}

void free_on_close(BValue v) {
  if (IS_POINTER(v) && v != BSTS_BVALUE_NULL && GC_base(bsts_bvalue_to_ptr(v)) != NULL) {
    push(BSTS_PTR(BSTS_OBJ, v));
  }
}

// Returns NULl when there is nothing to pop
static BSTS_OBJ* pop(void) {
  Stack next;
  Stack current;
  do {
    current = atomic_load(&statics);
    if (current.head == NULL) {
      return NULL;
    }
    next.head = current.head->next; //set the head to the next node
  } while(!atomic_compare_exchange_weak(&statics, &current, next));
  BSTS_OBJ* rc = current.head->value;
  GC_free(current.head);
  return rc;
}

// The collector opens with a 64 KiB heap and grows it only when a
// collection leaves too little of it free. A program that allocates fast but
// keeps almost nothing alive never grows it, and so collects after every
// 180 KiB or so that it allocates: tens of thousands of collections a second
// for a tight loop over small structs. A 2 MiB heap spaces them twenty times
// further apart for 2 MiB of address space, which is only touched as it is
// used.
#define BSTS_INITIAL_HEAP_BYTES ((size_t)2 * 1024 * 1024)

// How many threads mark during a collection. Left alone, the collector uses
// one per CPU from the moment the program starts a second thread, which the
// first worker of the Prog runtime is. One is the better setting for Bosatsu
// programs as they are compiled today:
//
// - With more than one, the collector refills a free list another way: it
//   lets go of the allocation lock while it sweeps, and takes the lock that
//   guards marking twice. Workers that allocate at the same time queue for
//   their refills either way, and this way they get through them about half
//   as fast.
// - A list cell holds its head before its tail, and the collector follows the
//   last pointer of a cell first. It runs down the whole spine with every
//   head left waiting on the mark stack, and keeps waking the other markers
//   to take a few of those heads each, which costs more than marking them.
//
// What one marker gives up is speed on a large live heap that branches, such
// as a tree, which several markers do mark faster.
//
// GC_MARKERS in the environment overrides this.
#define BSTS_GC_MARKERS 1

// A main calls this once, first.
void bsts_gc_init(void) {
  // GC_set_markers_count arrived in bdwgc 8.2.0, and gc.h declares it for a
  // threaded build only. With an older collector the number stays the
  // collector's own choice.
#if defined(GC_THREADS) && defined(GC_VERSION_MAJOR) \
    && (GC_VERSION_MAJOR > 8 || (GC_VERSION_MAJOR == 8 && GC_VERSION_MINOR >= 2))
  // GC_init reads it, and only then.
  GC_set_markers_count(BSTS_GC_MARKERS);
#endif
  // An Array or Bytes slice, and a Bytes or String that shares another
  // value's bytes, keep only a pointer into the middle of the storage they
  // read. This is the collector's default, set here because the runtime
  // depends on it.
  GC_set_all_interior_pointers(1);
  GC_init();
}

// Generated mains call this once, straight after bsts_gc_init.
void init_statics(void) {
  Stack empty;
  empty.head = NULL;
  atomic_store(&statics, empty);
  // GC_INITIAL_HEAP_SIZE in the environment may already have asked for more.
  size_t heap = GC_get_heap_size();
  if (heap < BSTS_INITIAL_HEAP_BYTES) {
    // On failure the heap stays as it was and grows on demand.
    (void)GC_expand_hp(BSTS_INITIAL_HEAP_BYTES - heap);
  }
}

// Externals:
// alloc_external/get_external are for non-GC payloads that require explicit
// finalization. GC-managed payloads should be represented directly as BValue
// pointers and cast with BSTS_PTR/BSTS_VALUE_FROM_PTR.
void free_external(void* ex, void* data) {
  BSTS_FreeFn ex_free = (BSTS_FreeFn)data;
#if defined(BSTS_RUNTIME_DEBUG_CHECKS)
  assert(ex_free != NULL);
#endif
  ex_free(ex);
}

BValue alloc_external(void* data, BSTS_FreeFn free) {
    BSTS_External* ext = GC_malloc(sizeof(BSTS_External));
    ext->external = data;
#if defined(BSTS_RUNTIME_DEBUG_CHECKS)
    assert(free != NULL);
#endif
    GC_register_finalizer(ext, free_external, free, NULL, NULL);
    return BSTS_VALUE_FROM_PTR(ext);
}

void* get_external(BValue v) {
  // Externals can be static also, top level external values
  BSTS_External* ext = BSTS_PTR(BSTS_External, v);
  return ext->external;
}

static char bsts_empty_string_bytes[1] = {0};

static inline size_t bsts_string_len_of(const BSTS_String* str) {
  return str->len_meta & (BSTS_STRING_INLINE16_FLAG - 1);
}

static inline _Bool bsts_string_is_inline16(const BSTS_String* str) {
  return (str->len_meta & BSTS_STRING_INLINE16_FLAG) != 0;
}

static inline void bsts_string_set_len_meta(BSTS_String* str, size_t len, _Bool is_inline16) {
  if (len >= BSTS_STRING_LEN_LIMIT) {
    bsts_abort_string_len_too_large(len, "bsts_string_set_len_meta");
  }
  str->len_meta = len | (is_inline16 ? BSTS_STRING_INLINE16_FLAG : (size_t)0);
}

static inline const char* bsts_string_data_ptr(const BSTS_String* str) {
  size_t len = bsts_string_len_of(str);
  if (len == 0) return bsts_empty_string_bytes;
  if (bsts_string_is_inline16(str)) {
    return (const char*)str->payload.inl;
  }
  return str->payload.ext.bytes + str->payload.ext.offset;
}

static inline char* bsts_string_mut_data_ptr(BSTS_String* str) {
  size_t len = bsts_string_len_of(str);
  if (len == 0) return bsts_empty_string_bytes;
  if (bsts_string_is_inline16(str)) {
    return (char*)str->payload.inl;
  }
  return (char*)(str->payload.ext.bytes + str->payload.ext.offset);
}

BSTS_String_View bsts_string_view_ref(const BValue* value_ref) {
  BValue value = *value_ref;
  if (bsts_is_tiny_string(value)) {
    BSTS_String_View view;
    view.len = bsts_tiny_string_len(value);
    view.bytes = bsts_tiny_string_data_ptr(value_ref);
    return view;
  }
  const BSTS_String* str = BSTS_CONST_PTR(BSTS_String, value);
  BSTS_String_View view;
  view.len = bsts_string_len_of(str);
  view.bytes = bsts_string_data_ptr(str);
  return view;
}

size_t bsts_string_utf8_len_ref(const BValue* str) {
  return bsts_string_view_ref(str).len;
}

const char* bsts_string_utf8_bytes_ref(const BValue* str) {
  return bsts_string_view_ref(str).bytes;
}

char* bsts_string_utf8_bytes_mut(BValue value) {
  if (bsts_is_tiny_string(value)) {
    fprintf(stderr, "attempted mutable access to tiny inline string\n");
    abort();
  }
  BSTS_String* str = BSTS_PTR(BSTS_String, value);
  if (bsts_string_is_inline16(str)) {
    return (char*)str->payload.inl;
  }
  if (bsts_string_len_of(str) == 0) return bsts_empty_string_bytes;
  if (str->payload.ext.offset != 0) {
    fprintf(stderr, "attempted mutable access to sliced string bytes\n");
    abort();
  }
  if (GC_base((void*)str->payload.ext.bytes) == NULL) {
    fprintf(stderr, "attempted mutable access to non-owned string bytes\n");
    abort();
  }
  return (char*)str->payload.ext.bytes;
}

static inline BValue bsts_string_inline16_from_bytes_copy(size_t len, const char* bytes) {
  if (len > 0 && bytes == NULL) {
    fprintf(stderr, "bsts_string_inline16_from_bytes_copy: non-zero length with NULL bytes\n");
    abort();
  }
  BSTS_String* str = GC_malloc(sizeof(BSTS_String));
  if (str == NULL) {
    perror("failed to GC_malloc in bsts_string_inline16_from_bytes_copy");
    abort();
  }
  bsts_string_set_len_meta(str, len, 1);
  if (len > 0) {
    memcpy(str->payload.inl, bytes, len);
  }
  if (len < MEDIUM_STRING_MAX_LEN) {
    str->payload.inl[len] = 0;
  }
  return BSTS_VALUE_FROM_PTR(str);
}

BValue bsts_string_mut(size_t len) {
  bsts_abort_string_len_too_large(len, "bsts_string_mut");
  if (len <= MEDIUM_STRING_MAX_LEN) {
    BSTS_String* str = GC_malloc(sizeof(BSTS_String));
    if (str == NULL) {
      perror("failed to GC_malloc in bsts_string_mut");
      abort();
    }
    bsts_string_set_len_meta(str, len, 1);
    if (len < MEDIUM_STRING_MAX_LEN) {
      str->payload.inl[len] = 0;
    }
    return BSTS_VALUE_FROM_PTR(str);
  }

  BSTS_String* str = GC_malloc(sizeof(BSTS_String));
  if (str == NULL) {
      perror("failed to GC_malloc in bsts_string_mut");
      abort();
  }
  bsts_string_set_len_meta(str, len, 0);
  str->payload.ext.offset = 0;
  char* bytes = GC_malloc_atomic(BSTS_BUFFER_BYTES(sizeof(char) * len));
  if (bytes == NULL) {
      perror("failed to GC_malloc in bsts_string_mut");
      abort();
  }
  str->payload.ext.bytes = bytes;
  return BSTS_VALUE_FROM_PTR(str);
}

// this copies the bytes in, it does not take ownership
BValue bsts_string_from_utf8_bytes_copy(size_t len, const char* bytes) {
  bsts_abort_string_len_too_large(len, "bsts_string_from_utf8_bytes_copy");
  if (len > 0 && bytes == NULL) {
    fprintf(stderr, "bsts_string_from_utf8_bytes_copy: non-zero length with NULL bytes\n");
    abort();
  }
  if (len <= TINY_STRING_MAX_LEN) {
    if (len == 0) return bsts_tiny_string_from_bytes(0, "");
    return bsts_tiny_string_from_bytes(len, bytes);
  }
  if (len <= MEDIUM_STRING_MAX_LEN) {
    return bsts_string_inline16_from_bytes_copy(len, bytes);
  }
  BValue result = bsts_string_mut(len);
  if (len > 0) {
    memcpy(bsts_string_utf8_bytes_mut(result), bytes, len);
  }
  return result;
}


BValue bsts_string_from_utf8_bytes_static(size_t len, const char* bytes) {
  bsts_abort_string_len_too_large(len, "bsts_string_from_utf8_bytes_static");
  if (len > 0 && bytes == NULL) {
    fprintf(stderr, "bsts_string_from_utf8_bytes_static: non-zero length with NULL bytes\n");
    abort();
  }
  if (len <= TINY_STRING_MAX_LEN) {
    if (len == 0) return bsts_tiny_string_from_bytes(0, "");
    return bsts_tiny_string_from_bytes(len, bytes);
  }
  if (len <= MEDIUM_STRING_MAX_LEN) {
    return bsts_string_inline16_from_bytes_copy(len, bytes);
  }
  // Not GC_malloc_atomic: the collector has to see the pointer to bytes,
  // which may be memory it owns (utf8_Bytes_to_String shares the buffer of
  // its Bytes). An atomic header would let that buffer be collected while
  // the String is still in use.
  BSTS_String* str = GC_malloc(sizeof(BSTS_String));
  if (str == NULL) {
    perror("failed to GC_malloc in bsts_string_from_utf8_bytes_static");
    abort();
  }
  bsts_string_set_len_meta(str, len, 0);
  str->payload.ext.offset = 0;
  if (len == 0 && bytes == NULL) {
    str->payload.ext.bytes = bsts_empty_string_bytes;
  }
  else {
    str->payload.ext.bytes = bytes;
  }
  return BSTS_VALUE_FROM_PTR(str);
}

// Decodes bytes[0..len) as bsts_string_from_utf8_lossy documents. Writes the
// result to out unless out is NULL, and returns its length in bytes, so one
// call with NULL sizes the buffer for a second call.
static size_t bsts_utf8_lossy_decode(const unsigned char* bytes, size_t len, char* out) {
  size_t out_len = 0;
  size_t i = 0;
  while (i < len) {
    // Step the DFA from ACCEPT until it returns to ACCEPT (a whole code point),
    // the next byte would be an error, or the input ends. Table 3-7 lists the
    // exact range each byte of a code point may take, so the DFA errs at the
    // first byte that no well-formed code point continues with, and
    // bytes[i..end) is the longest prefix of a well-formed code point that
    // starts at i: Unicode's maximal subpart.
    uint32_t state = BSTS_UTF8_DFA_ACCEPT;
    size_t end = i;
    while (end < len) {
      uint32_t next = bsts_utf8_dfa_step(state, bytes[end]);
      if (bsts_utf8_dfa_is_error(next)) break;
      state = next;
      end++;
      if ((state & 31) == BSTS_UTF8_DFA_ACCEPT) break;
    }
    const char* piece;
    size_t piece_len;
    if (end > i && (state & 31) == BSTS_UTF8_DFA_ACCEPT) {
      piece = (const char*)(bytes + i);
      piece_len = end - i;
      i = end;
    }
    else {
      piece = "\xef\xbf\xbd"; // U+FFFD
      piece_len = 3;
      // An empty subpart means no well-formed code point starts with bytes[i]
      // (a continuation byte, C0, C1, or F5..FF), so that byte alone is
      // replaced.
      i = (end > i) ? end : i + 1;
    }
    if (out != NULL) {
      memcpy(out + out_len, piece, piece_len);
    }
    out_len += piece_len;
  }
  return out_len;
}

BValue bsts_string_from_utf8_lossy(size_t len, const char* bytes) {
  if (bsts_utf8_is_valid(bytes, len)) {
    return bsts_string_from_utf8_bytes_copy(len, bytes);
  }
  // Each step of bsts_utf8_lossy_decode consumes at least one byte and writes
  // at most three, so out_len <= 3 * len, far from overflowing a 64-bit size_t.
  const unsigned char* p = (const unsigned char*)bytes;
  size_t out_len = bsts_utf8_lossy_decode(p, len, NULL);
  if (out_len <= MEDIUM_STRING_MAX_LEN) {
    // bsts_string_from_utf8_bytes_copy picks the tiny or inline form a string
    // this short must have, which bsts_string_mut does not.
    char small[MEDIUM_STRING_MAX_LEN];
    bsts_utf8_lossy_decode(p, len, small);
    return bsts_string_from_utf8_bytes_copy(out_len, small);
  }
  BValue result = bsts_string_mut(out_len);
  bsts_utf8_lossy_decode(p, len, bsts_string_utf8_bytes_mut(result));
  return result;
}

int bsts_string_code_point_to_utf8(int code_point, char* output) {
    // Validate the code point
    if (code_point < 0 || code_point > 0x10FFFF ||
        (code_point >= 0xD800 && code_point <= 0xDFFF)) {
        // Invalid code point
        return -1;
    }

    if (code_point <= 0x7F) {
        // 1-byte sequence (ASCII)
        output[0] = (char)code_point;
        return 1;
    } else if (code_point <= 0x7FF) {
        // 2-byte sequence
        output[0] = (char)(0xC0 | ((code_point >> 6) & 0x1F));
        output[1] = (char)(0x80 | (code_point & 0x3F));
        return 2;
    } else if (code_point <= 0xFFFF) {
        // 3-byte sequence
        output[0] = (char)(0xE0 | ((code_point >> 12) & 0x0F));
        output[1] = (char)(0x80 | ((code_point >> 6) & 0x3F));
        output[2] = (char)(0x80 | (code_point & 0x3F));
        return 3;
    } else if (code_point <= 0x10FFFF) {
        // 4-byte sequence
        output[0] = (char)(0xF0 | ((code_point >> 18) & 0x07));
        output[1] = (char)(0x80 | ((code_point >> 12) & 0x3F));
        output[2] = (char)(0x80 | ((code_point >> 6) & 0x3F));
        output[3] = (char)(0x80 | (code_point & 0x3F));
        return 4;
    }

    // Should not reach here
    return -1;
}

_Bool bsts_string_equals_slow(BValue left, BValue right) {
  if (left == right) {
    return 1;
  }
  BSTS_String_View lview = bsts_string_view_ref(&left);
  BSTS_String_View rview = bsts_string_view_ref(&right);
  if (lview.len != rview.len) return 0;
  if (lview.len == 0) return 1;
  return memcmp(lview.bytes, rview.bytes, lview.len) == 0;
}

int bsts_string_cmp(BValue left, BValue right) {
  if (left == right) {
    return 0;
  }
  BSTS_String_View lview = bsts_string_view_ref(&left);
  BSTS_String_View rview = bsts_string_view_ref(&right);

  size_t llen = lview.len;
  size_t rlen = rview.len;
  size_t min_len = (llen <= rlen) ? llen : rlen;
  // All Bosatsu strings are valid UTF-8. Lexicographic comparison of valid UTF-8
  // byte sequences matches lexicographic comparison of their Unicode scalar values.
  int cmp = memcmp(lview.bytes, rview.bytes, min_len);
  if (cmp < 0) return -1;
  if (cmp > 0) return 1;
  return (llen < rlen) ? -1 : ((llen > rlen) ? 1 : 0);
}

// Sizes for the block loop in bsts_utf8_is_valid, which explains them.
enum {
  // bytes per block, the bytes bsts_utf8_ascii32 checks at once
  BSTS_UTF8_BLOCK = 32,
  // bytes both runs over a block step: one more than the most continuation
  // bytes in a row that valid UTF-8 has
  BSTS_UTF8_RUN_OVERLAP = 4,
  // bytes each run steps: (32 + 4) / 2 = 18. Equal lengths let one loop step
  // both runs together.
  BSTS_UTF8_RUN_LEN = (BSTS_UTF8_BLOCK + BSTS_UTF8_RUN_OVERLAP) / 2,
  // where the second run starts, so it ends at the block's last byte:
  // 32 - 18 = 14
  BSTS_UTF8_SECOND_RUN_START = BSTS_UTF8_BLOCK - BSTS_UTF8_RUN_LEN
};

// Whether the 32 bytes at p are all ASCII. memcpy loads the words, so p needs
// no alignment.
static inline _Bool bsts_utf8_ascii32(const unsigned char* p) {
  uint64_t w0, w1, w2, w3;
  memcpy(&w0, p, 8);
  memcpy(&w1, p + 8, 8);
  memcpy(&w2, p + 16, 8);
  memcpy(&w3, p + 24, 8);
  return ((w0 | w1 | w2 | w3) & 0x8080808080808080ULL) == 0;
}

_Bool bsts_utf8_is_valid(const char* bytes, size_t len) {
  const unsigned char* p = (const unsigned char*)bytes;
  uint32_t state = BSTS_UTF8_DFA_ACCEPT;
  size_t i = 0;
  while (len - i >= BSTS_UTF8_BLOCK) {
    if ((state & 31) == BSTS_UTF8_DFA_ACCEPT && bsts_utf8_ascii32(p + i)) {
      // ASCII bytes step ACCEPT to ACCEPT
      i += BSTS_UTF8_BLOCK;
      continue;
    }
    // Each step needs the state from the step before, so one run over the
    // block would be a chain of 32 steps, each waiting on the last. We split
    // the block into two runs of 18 steps that don't depend on each other,
    // so the CPU can execute them at the same time:
    //
    //   byte:    0 ........ 13 | 14 15 16 17 | 18 ........ 31
    //   first:   from `state` ---------------|
    //   second:                |--------------------- from SYNC
    //
    // `second` can't start from the real state at byte 14: only `first`
    // computes that, and waiting for it would rebuild the chain. It starts in
    // SYNC, which skips continuation bytes and then steps as ACCEPT does. So
    // `second` skips the tail of any code point that began before byte 14,
    // and starts checking at the first byte from 14 on that begins a code
    // point. That is sound only if `first` checks every byte `second` skips,
    // so the runs overlap on bytes 14..17:
    //
    // - Valid UTF-8 has at most 3 continuation bytes in a row. If `first`
    //   reaches byte 17 with no error, one of bytes 14..17 begins a code
    //   point, so `second` stops skipping at a byte `first` checked.
    // - A byte that begins a code point is valid only in ACCEPT, and `first`
    //   checked this one, so the real state before it is ACCEPT, which is how
    //   `second` steps it. From there `second` makes the same steps as one
    //   run over the block would, so it ends in the real state, or in an
    //   error if the block has one at or after that byte. An error before
    //   that byte is in `first`.
    //
    // An overlap of 3 bytes would miss an error. Take F0 90 80 80 at bytes
    // 13..16, then a stray continuation byte 80 at 17. With `first` over
    // bytes 0..16 and `second` from 14, `first` sees a whole code point,
    // and `second` skips bytes 14..17 as continuation bytes.
    uint32_t first = state;
    uint32_t second = BSTS_UTF8_DFA_SYNC;
    for (int k = 0; k < BSTS_UTF8_RUN_LEN; k++) {
      // byte k of the block, then byte 14 + k
      first = bsts_utf8_dfa_step(first, p[i + k]);
      second = bsts_utf8_dfa_step(second, p[i + BSTS_UTF8_SECOND_RUN_START + k]);
    }
    // Errors persist, so a run that hit one ends in one, and one check per
    // run suffices. An error in `second` would also carry into `state` and
    // fail the check at the end; checking it here only stops early.
    if (bsts_utf8_dfa_is_error(first) || bsts_utf8_dfa_is_error(second)) {
      return 0;
    }
    state = second;
    i += BSTS_UTF8_BLOCK;
  }
  for (; i < len; i++) {
    state = bsts_utf8_dfa_step(state, p[i]);
  }
  // every error state differs from ACCEPT
  return (state & 31) == BSTS_UTF8_DFA_ACCEPT;
}

_Bool bsts_utf8_is_valid_prefix(const char* bytes, size_t len, size_t* complete_len) {
  const unsigned char* p = (const unsigned char*)bytes;
  // Split the bytes at `start`, the last byte of the last 3 that is not a
  // continuation byte, or at len if there is none. If the bytes are a valid
  // prefix, `start` is where their last code point, complete or not, begins:
  // - An incomplete code point has at most 3 bytes, and only its first is
  //   not a continuation byte, so `start` is its first byte.
  // - Otherwise the bytes are well-formed. If their last code point has at
  //   most 3 bytes, `start` is its first byte. If it has 4, its last 3 are
  //   continuation bytes, and `start` = len.
  // So the bytes are a valid prefix exactly when bytes[0..start) is
  // well-formed, which leaves the DFA in ACCEPT, and the DFA steps from
  // ACCEPT over bytes[start..len) to a state that is not an error. (Every
  // state that is not an error has bytes that lead it back to ACCEPT.)
  size_t start = len;
  size_t back = (len < 3) ? len : 3;
  for (size_t k = 1; k <= back; k++) {
    if ((p[len - k] & 0xc0) != 0x80) {
      start = len - k;
      break;
    }
  }
  uint32_t state = BSTS_UTF8_DFA_ACCEPT;
  for (size_t i = start; i < len; i++) {
    state = bsts_utf8_dfa_step(state, p[i]);
  }
  if (bsts_utf8_dfa_is_error(state) || !bsts_utf8_is_valid(bytes, start)) {
    return 0;
  }
  // bytes[start..len) is empty, or one byte that is not a continuation byte
  // followed by continuation bytes, so it is at most one code point: complete
  // when the DFA is back in ACCEPT, and otherwise the incomplete one.
  *complete_len = ((state & 31) == BSTS_UTF8_DFA_ACCEPT) ? len : start;
  return 1;
}

// Return the UTF-8 code point width at `offset`: 1, 2, 3, 4, or -1 for an
// invalid byte offset/lead byte. String values are assumed valid UTF-8 by the
// typed frontend, so we don't re-validate continuation bytes here.
int bsts_string_code_point_bytes(BValue value, size_t offset) {
    BSTS_String_View view = bsts_string_view_ref(&value);
    if (offset >= view.len) return -1;
    const unsigned char c = (const unsigned char)view.bytes[offset];
    if (c <= 0x7F) return 1;
    if ((c & 0xE0) == 0xC0) return 2;
    if ((c & 0xF0) == 0xE0) return 3;
    if ((c & 0xF8) == 0xF0) return 4;
    return -1;
}

/**
 * return char at the given offset.
 * String inputs are assumed valid UTF-8 from the type-directed pipeline, so
 * this decodes directly from the leading byte class.
 */
BValue bsts_string_char_at(BValue value, size_t offset) {
    BSTS_String_View view = bsts_string_view_ref(&value);
    if (offset >= view.len) {
        // Invalid input
        return 0;
    }

    // cast to an unsigned char for the math below
    const char* bytes = view.bytes;
    const unsigned char *s = (const unsigned char*)(bytes + offset);
    unsigned char c = s[0];
    size_t remaining = view.len - offset;
    uint32_t code_point = 0;

    if (c <= 0x7F) {
        // 1-byte sequence (ASCII)
        code_point = c;
    } else if ((c & 0xE0) == 0xC0) {
        // 2-byte sequence
        if (remaining < 2) return 0;
        code_point = ((c & 0x1F) << 6) | (s[1] & 0x3F);
    } else if ((c & 0xF0) == 0xE0) {
        // 3-byte sequence
        if (remaining < 3) return 0;
        code_point = ((c & 0x0F) << 12) | ((s[1] & 0x3F) << 6) | (s[2] & 0x3F);
    } else if ((c & 0xF8) == 0xF0) {
        // 4-byte sequence
        if (remaining < 4) return 0;
        code_point = ((c & 0x07) << 18) | ((s[1] & 0x3F) << 12) | ((s[2] & 0x3F) << 6) | (s[3] & 0x3F);
    } else {
        // Invalid UTF-8 leading byte
        return 0;
    }

    // Return the code point value
    return bsts_char_from_code_point(code_point);
}

// (&string, size_t, size_t) -> string
BValue bsts_string_substring(BValue value, size_t start, size_t end) {
  BSTS_String_View view = bsts_string_view_ref(&value);
  size_t len = view.len;
  if (end < start || end > len) {
    // this is invalid
    return 0;
  }
  size_t new_len = end - start;
  if (new_len == 0) {
    // empty string, should probably be a constant
    return bsts_string_from_utf8_bytes_static(0, NULL);
  }
  else if (new_len <= MEDIUM_STRING_MAX_LEN) {
    return bsts_string_from_utf8_bytes_copy(new_len, view.bytes + start);
  }
  else {
    if (bsts_is_tiny_string(value)) {
      return bsts_string_from_utf8_bytes_copy(new_len, view.bytes + start);
    }
    const BSTS_String* str = BSTS_CONST_PTR(BSTS_String, value);
    if (bsts_string_is_inline16(str)) {
      return bsts_string_from_utf8_bytes_copy(new_len, view.bytes + start);
    }
    // Keep the base pointer and track the offset to avoid copying.
    BSTS_String* res = GC_malloc(sizeof(BSTS_String));
    if (res == NULL) {
      perror("failed to GC_malloc in bsts_string_substring");
      abort();
    }
    bsts_string_set_len_meta(res, new_len, 0);
    res->payload.ext.offset = str->payload.ext.offset + start;
    res->payload.ext.bytes = str->payload.ext.bytes;
    return BSTS_VALUE_FROM_PTR(res);
  }
}

// (String, size_t) -> String
BValue bsts_string_substring_tail(BValue value, size_t byte_offset) {
  return bsts_string_substring(value, byte_offset, bsts_string_utf8_len_ref(&value));
}

// A string is shorter than BSTS_STRING_LEN_LIMIT = 2^63 bytes, so every offset
// into one, and the length itself, fits in an int64_t and is never -1.
int64_t bsts_string_find(BValue haystack, BValue needle, size_t start) {
    if (bsts_is_tiny_string(haystack) && bsts_is_tiny_string(needle)) {
      size_t haystack_len = bsts_tiny_string_len(haystack);
      size_t needle_len = bsts_tiny_string_len(needle);
      if (needle_len == 0) {
        return (start <= haystack_len) ? (int64_t)start : -1;
      }
      if (haystack_len < needle_len) return -1;
      if (start > haystack_len - needle_len) return -1;
      for (size_t i = start; i <= haystack_len - needle_len; i++) {
        size_t j = 0;
        for (; j < needle_len; j++) {
          if (bsts_tiny_string_u8_at(haystack, i + j) != bsts_tiny_string_u8_at(needle, j)) break;
        }
        if (j == needle_len) return (int64_t)i;
      }
      return -1;
    }

    BSTS_String_View haystack_view = bsts_string_view_ref(&haystack);
    BSTS_String_View needle_view = bsts_string_view_ref(&needle);

    size_t haystack_len = haystack_view.len;
    size_t needle_len = needle_view.len;
    const char* haystack_bytes = haystack_view.bytes;
    const char* needle_bytes = needle_view.bytes;
    if (needle_len == 0) {
        // Empty needle matches at start
        return (start <= haystack_len) ? (int64_t)start : -1;
    }

    if (haystack_len < needle_len) return -1;
    if (start > haystack_len - needle_len) {
        // Start position is out of bounds
        return -1;
    }
    // A needle sliced from the haystack at `start` is the bytes there, so
    // dropping a known prefix of a slice costs O(1) instead of O(needle_len).
    if (haystack_bytes + start == needle_bytes) return (int64_t)start;

    // The maximum valid start index is haystack_len - needle_len
    for (size_t i = start; i <= haystack_len - needle_len; i++) {
        if (haystack_bytes[i] == needle_bytes[0]) {
            // Potential match found, check the rest of the needle
            size_t j;
            for (j = 1; j < needle_len; j++) {
                if (haystack_bytes[i + j] != needle_bytes[j]) {
                    break;
                }
            }
            if (j == needle_len) {
                // Full match found
                return (int64_t)i;
            }
        }
    }

    // No match found
    return -1;
}

int64_t bsts_string_rfind(BValue haystack, BValue needle, size_t start) {
    if (bsts_is_tiny_string(haystack) && bsts_is_tiny_string(needle)) {
      size_t hlen = bsts_tiny_string_len(haystack);
      size_t nlen = bsts_tiny_string_len(needle);
      if (hlen < nlen) return -1;
      // Clamp start to last possible position where needle fits
      size_t max_pos = hlen - nlen;
      size_t i = (start > max_pos) ? max_pos : start;
      for (;; ) {
        size_t j = 0;
        for (; j < nlen; j++) {
          if (bsts_tiny_string_u8_at(haystack, i + j) != bsts_tiny_string_u8_at(needle, j)) break;
        }
        if (j == nlen) return (int64_t)i;
        if (i == 0) break;
        i--;
      }
      return -1;
    }

    BSTS_String_View h = bsts_string_view_ref(&haystack);
    BSTS_String_View n = bsts_string_view_ref(&needle);

    size_t hlen = h.len;
    size_t nlen = n.len;
    const char* hbytes = h.bytes;
    const char* nbytes = n.bytes;

    if (hlen < nlen) return -1;

    // Clamp start to last possible position where needle fits
    size_t max_pos = hlen - nlen;
    size_t i = (start > max_pos) ? max_pos : start;
    if (nlen == 0) return (int64_t)i;
    // as in bsts_string_find: this makes dropping a known suffix O(1)
    if (hbytes + i == nbytes) return (int64_t)i;

    for (;; ) {
        if (hbytes[i] == nbytes[0]) {
            size_t j = 1;
            for (; j < nlen; j++) {
                if (hbytes[i + j] != nbytes[j]) break;
            }
            if (j == nlen) return (int64_t)i;
        }
        if (i == 0) break;
        i--;
    }
    return -1;
}

// fwrite, unlike printf's %.*s, writes embedded NUL bytes and takes a size_t
// length.
void bsts_string_println(BValue v) {
  BSTS_String_View view = bsts_string_view_ref(&v);
  fwrite(view.bytes, 1, view.len, stdout);
  fputc('\n', stdout);
}

void bsts_string_print(BValue v) {
  BSTS_String_View view = bsts_string_view_ref(&v);
  fwrite(view.bytes, 1, view.len, stdout);
}

int32_t bsts_integer_to_int32(BValue bint) {
    if (IS_SMALL(bint)) {
        int64_t small = GET_SMALL_INT(bint);
        if (small < INT32_MIN) {
            return INT32_MIN;
        }
        return (int32_t)small;
    }

    BSTS_Integer* bi = GET_BIG_INT(bint);
    if (bi->len == 0) return 0;

    uint32_t low = bi->words[0];
    if (bi->sign == 0) { // positive
        return (int32_t)low;  // truncation
    } else {
        uint64_t mag = low;
        if (bi->len > 1 || mag > (uint64_t)INT32_MAX + 1) {
            // out of range
            return INT32_MIN;

        }
        int64_t val = -(int64_t)mag;
        return (int32_t)val;
    }
}


BSTS_Integer* bsts_integer_alloc(size_t size) {
    size_t bytes = sizeof(BSTS_Integer) + size * sizeof(uint32_t);
    BSTS_Integer* integer = (BSTS_Integer*)GC_malloc_atomic(BSTS_BUFFER_BYTES(bytes));
    if (integer == NULL) {
        perror("failed to alloc BSTS_Integer");
        abort();
    }
    integer->len = size;
    integer->sign = 0;
    return integer; // Low bit is 0 since it's a pointer
}

static BValue bsts_maybe_small_int_words(_Bool is_pos, size_t size, const uint32_t* words) {
    if (size == 0) {
      return bsts_small_int_from_int64_unchecked(0);
    }
    while ((size > 1) && (words[size - 1] == 0U)) {
      size--;
    }
    if (size > 2) {
      return BSTS_BVALUE_NULL;
    }

    uint64_t magnitude = (uint64_t)words[0];
    if (size == 2) {
      uint32_t high = words[1];
      // Any high bits above payload bit 62 cannot fit in small-int form.
      if (high > UINT32_C(0x40000000)) {
        return BSTS_BVALUE_NULL;
      }
      magnitude |= ((uint64_t)high << 32);
    }

    if (magnitude == 0U) {
      return bsts_small_int_from_int64_unchecked(0);
    }

    if (is_pos) {
      if (magnitude > (uint64_t)BSTS_SMALL_INT_MAX) {
        return BSTS_BVALUE_NULL;
      }
      return bsts_small_int_from_int64_unchecked((int64_t)magnitude);
    }

    uint64_t min_mag = UINT64_C(1) << 62;
    if (magnitude > min_mag) {
      return BSTS_BVALUE_NULL;
    }
    if (magnitude == min_mag) {
      return bsts_small_int_from_int64_unchecked(BSTS_SMALL_INT_MIN);
    }
    return bsts_small_int_from_int64_unchecked(-(int64_t)magnitude);
}

BValue bsts_integer_from_words_copy(_Bool is_pos, size_t size, const uint32_t* words) {
    // remove any leading 0 words
    while ((size > 1) && (words[size - 1] == 0)) {
      size--;
    }
    if (size <= 2U) {
      BValue maybe = bsts_maybe_small_int_words(is_pos, size, words);
      if (maybe) return maybe;
    }
    BSTS_Integer* integer = bsts_integer_alloc(size);
    integer->sign = !is_pos; // sign: 0 for positive, 1 for negative
    memcpy(integer->words, words, size * sizeof(uint32_t));
    return BSTS_VALUE_FROM_PTR(integer);
}

static BValue bsts_integer_finish_allocated_words(_Bool is_pos, size_t size, BSTS_Integer* integer) {
    while ((size > 1) && (integer->words[size - 1] == 0U)) {
      size--;
    }
    if (size <= 2U) {
      BValue maybe = bsts_maybe_small_int_words(is_pos, size, integer->words);
      if (maybe) return maybe;
    }
    integer->len = size;
    integer->sign = !is_pos;
    return BSTS_VALUE_FROM_PTR(integer);
}

BValue bsts_integer_from_int64_slow(int64_t result) {
  BValue maybe = bsts_small_int_from_int64_maybe(result);
  if (maybe != BSTS_BVALUE_NULL) {
      return maybe;
  }
  uint32_t words[2];
  size_t size = bsts_u64_to_words(bsts_abs_i64(result), words);
  return bsts_integer_from_words_copy(result >= 0, size, words);
}

BValue bsts_integer_from_uint64(uint64_t result) {
  if (result <= (uint64_t)BSTS_SMALL_INT_MAX) {
      return bsts_small_int_from_int64_unchecked((int64_t)result);
  }
  uint32_t words[2];
  size_t size = bsts_u64_to_words(result, words);
  return bsts_integer_from_words_copy(1, size, words);
}

uint64_t bsts_integer_to_low_uint64(BValue bint) {
  if (IS_SMALL(bint)) {
    return (uint64_t)(int64_t)GET_SMALL_INT(bint);
  }

  BSTS_Integer* bi = GET_BIG_INT(bint);
  uint64_t low = 0;
  if (bi->len > 0) low |= (uint64_t)bi->words[0];
  if (bi->len > 1) low |= ((uint64_t)bi->words[1]) << 32;
  if (!bi->sign) return low;
  return (~low) + UINT64_C(1);
}

static unsigned bsts_u32_msb_index(uint32_t word) {
#if defined(__clang__) || defined(__GNUC__)
  return (unsigned)(31U - (unsigned)__builtin_clz(word));
#else
  unsigned idx = 0;
  while (word >>= 1) {
    idx++;
  }
  return idx;
#endif
}

static unsigned bsts_u32_ctz_nonzero(uint32_t word) {
#if defined(__clang__) || defined(__GNUC__)
  return (unsigned)__builtin_ctz(word);
#else
  unsigned idx = 0;
  while ((word & 1U) == 0U) {
    word >>= 1;
    idx++;
  }
  return idx;
#endif
}

static unsigned bsts_u64_ctz_nonzero(uint64_t word) {
#if defined(__clang__) || defined(__GNUC__)
  return (unsigned)__builtin_ctzll(word);
#else
  unsigned idx = 0;
  while ((word & UINT64_C(1)) == UINT64_C(0)) {
    word >>= 1;
    idx++;
  }
  return idx;
#endif
}

static inline _Bool bsts_bigint_get_bit(const BSTS_Integer* bi, size_t bit_index) {
  size_t word_index = bit_index >> 5;
  if (word_index >= bi->len) return 0;
  return (bi->words[word_index] >> (bit_index & 31U)) & 1U;
}

static _Bool bsts_bigint_any_lower_bits(const BSTS_Integer* bi, size_t bit_count) {
  size_t full_words = bit_count >> 5;
  size_t limit = (full_words < bi->len) ? full_words : bi->len;
  for (size_t i = 0; i < limit; i++) {
    if (bi->words[i] != 0) return 1;
  }

  size_t rem_bits = bit_count & 31U;
  if (rem_bits == 0 || full_words >= bi->len) return 0;
  uint32_t mask = (UINT32_C(1) << rem_bits) - 1U;
  return (bi->words[full_words] & mask) != 0U;
}

double bsts_integer_to_double(BValue bint) {
  if (IS_SMALL(bint)) {
    return (double)GET_SMALL_INT(bint);
  }

  BSTS_Integer* bi = GET_BIG_INT(bint);
  size_t len = bi->len;
  while (len > 0 && bi->words[len - 1] == 0) {
    len--;
  }
  if (len == 0) return 0.0;

  uint32_t top_word = bi->words[len - 1];
  size_t exponent = (len - 1) * 32U + (size_t)bsts_u32_msb_index(top_word);

  if (exponent > 1023U) {
    return bi->sign ? -INFINITY : INFINITY;
  }

  if (exponent <= 52U) {
    uint64_t mag = 0;
    for (size_t i = len; i > 0; i--) {
      mag = (mag << 32) | (uint64_t)bi->words[i - 1];
    }
    double d = (double)mag;
    return bi->sign ? -d : d;
  }

  size_t shift = exponent - 52U;
  uint64_t top53 = 0;
  for (size_t bit = 0; bit < 53U; bit++) {
    if (bsts_bigint_get_bit(bi, shift + bit)) {
      top53 |= UINT64_C(1) << bit;
    }
  }

  if (shift > 0U) {
    _Bool half = bsts_bigint_get_bit(bi, shift - 1U);
    _Bool sticky = bsts_bigint_any_lower_bits(bi, shift - 1U);
    if (half && (sticky || (top53 & UINT64_C(1)) != 0U)) {
      top53 += UINT64_C(1);
      if (top53 == (UINT64_C(1) << 53)) {
        top53 >>= 1;
        exponent += 1U;
        if (exponent > 1023U) {
          return bi->sign ? -INFINITY : INFINITY;
        }
      }
    }
  }

  double d = ldexp((double)top53, (int)exponent - 52);
  return bi->sign ? -d : d;
}

BValue bsts_integral_float64_to_integer(double d) {
  if (d == 0.0) {
    return bsts_integer_from_int(0);
  }

  union {
    double d;
    uint64_t bits;
  } conv;
  conv.d = d;

  _Bool is_negative = (conv.bits >> 63) != 0;
  uint64_t exponent_bits = (conv.bits >> 52) & UINT64_C(0x7ff);
  uint64_t fraction = conv.bits & UINT64_C(0x000fffffffffffff);

  // Caller passes finite integral values; keep behavior safe for unexpected input.
  if (exponent_bits == UINT64_C(0x7ff)) {
    return bsts_integer_from_int(0);
  }
  if (exponent_bits == 0) {
    return bsts_integer_from_int(0);
  }

  int exponent = (int)exponent_bits - 1023;
  if (exponent < 0) {
    return bsts_integer_from_int(0);
  }

  uint64_t significand = (UINT64_C(1) << 52) | fraction;
  if (exponent <= 52) {
    uint64_t magnitude = significand >> (52 - exponent);
    uint32_t words[2] = {
      (uint32_t)(magnitude & UINT32_C(0xffffffff)),
      (uint32_t)(magnitude >> 32)
    };
    size_t size = (words[1] == 0) ? 1 : 2;
    return bsts_integer_from_words_copy(!is_negative, size, words);
  }

  size_t shift = (size_t)(exponent - 52);
  size_t word_shift = shift >> 5;
  unsigned bit_shift = (unsigned)(shift & 31U);

  // Max finite exponent is 1023, so this comfortably fits.
  uint32_t words[35] = {0};
  uint32_t low = (uint32_t)(significand & UINT32_C(0xffffffff));
  uint32_t high = (uint32_t)(significand >> 32);
  size_t size = word_shift + 3;

  if (bit_shift == 0U) {
    words[word_shift] = low;
    words[word_shift + 1] = high;
  } else {
    words[word_shift] = low << bit_shift;
    words[word_shift + 1] =
        (low >> (32U - bit_shift)) | (high << bit_shift);
    words[word_shift + 2] = high >> (32U - bit_shift);
  }

  while (size > 1 && words[size - 1] == 0U) {
    size--;
  }
  return bsts_integer_from_words_copy(!is_negative, size, words);
}

// Function to check equality between two BValues
_Bool bsts_integer_equals_slow(BValue left, BValue right) {
    if (left == right) { return 1; }

    _Bool l_is_small = IS_SMALL(left);
    _Bool r_is_small = IS_SMALL(right);

    if (l_is_small && r_is_small) {
        // Both are small integers, but they aren't equal
        return 0;
    } else if (!l_is_small && !r_is_small) {
        // Both are BSTS_Integer pointers
        BSTS_Integer* l_int = GET_BIG_INT(left);
        BSTS_Integer* r_int = GET_BIG_INT(right);

        // Compare sign
        if (l_int->sign != r_int->sign)
            return 0;
        // Compare length
        if (l_int->len != r_int->len)
            return 0;
        // Compare words
        for (size_t i = 0; i < l_int->len; ++i) {
            if (l_int->words[i] != r_int->words[i])
                return 0;
        }
        return 1; // All equal
    } else {
        // One is small integer, one is BSTS_Integer*
        // Ensure left is the small integer
        if (!l_is_small) {
            BValue temp = left;
            left = right;
            right = temp;
            _Bool temp_is_small = l_is_small;
            l_is_small = r_is_small;
            r_is_small = temp_is_small;
        }

        // Extract small integer value
        int64_t small_int_value = GET_SMALL_INT(left);
        BSTS_Integer* big_int = GET_BIG_INT(right);

        // Check sign
        _Bool big_int_sign = big_int->sign; // 0 for positive, 1 for negative
        _Bool small_int_sign = (small_int_value < 0) ? 1 : 0;
        if (big_int_sign != small_int_sign) {
            return 0; // Different signs
        }
        if (big_int->len == 0) {
          return small_int_value == 0;
        }

        uint32_t small_words[2];
        BSTS_Int_Operand small_operand;
        bsts_load_op_from_small(small_int_value, small_words, &small_operand);

        if (big_int->len != small_operand.len) {
          return 0;
        }
        for (size_t i = 0; i < big_int->len; i++) {
          if (big_int->words[i] != small_operand.words[i]) {
            return 0;
          }
        }
        return 1;
    }
}

int compare_abs(size_t len_a, uint32_t* words_a, size_t len_b, uint32_t* words_b) {
    if (len_a > len_b) {
        return 1;
    } else if (len_a < len_b) {
        return -1;
    } else {
        // Same length, compare from most significant word
        for (size_t i = len_a; i > 0; i--) {
            uint32_t word_a = words_a[i - 1];
            uint32_t word_b = words_b[i - 1];
            if (word_a > word_b) {
                return 1;
            } else if (word_a < word_b) {
                return -1;
            }
        }
        return 0;
    }
}

#if !defined(__SIZEOF_INT128__)
static _Bool bsts_mul_i64_overflow(int64_t left, int64_t right, int64_t* out) {
#if defined(__has_builtin)
#if __has_builtin(__builtin_mul_overflow)
    return __builtin_mul_overflow(left, right, out);
#endif
#endif
#if defined(__GNUC__) || defined(__clang__)
    return __builtin_mul_overflow(left, right, out);
#else
    if ((left == 0) || (right == 0)) {
      *out = 0;
      return 0;
    }
    if (left == -1) {
      if (right == INT64_MIN) return 1;
      *out = -right;
      return 0;
    }
    if (right == -1) {
      if (left == INT64_MIN) return 1;
      *out = -left;
      return 0;
    }

    if (left > 0) {
      if (right > 0) {
        if (left > (INT64_MAX / right)) return 1;
      } else {
        if (right < (INT64_MIN / left)) return 1;
      }
    } else {
      if (right > 0) {
        if (left < (INT64_MIN / right)) return 1;
      } else {
        if (left < (INT64_MAX / right)) return 1;
      }
    }
    *out = left * right;
    return 0;
#endif
}
#endif

static BValue bsts_integer_add_loaded(BSTS_Int_Operand left_operand, BSTS_Int_Operand right_operand) {
    BValue result = BSTS_BVALUE_NULL;
    if (left_operand.sign == right_operand.sign) {
        _Bool result_sign = left_operand.sign;
        size_t max_len = (left_operand.len > right_operand.len) ? left_operand.len : right_operand.len;
        BSTS_Integer* result_integer = bsts_integer_alloc(max_len + 1);
        uint32_t* result_words = result_integer->words;

        uint64_t carry = 0;
        size_t i = 0;
        for (; i < max_len; i++) {
            uint64_t left_word = (i < left_operand.len) ? left_operand.words[i] : 0;
            uint64_t right_word = (i < right_operand.len) ? right_operand.words[i] : 0;
            uint64_t sum = left_word + right_word + carry;
            result_words[i] = (uint32_t)(sum & UINT32_C(0xffffffff));
            carry = sum >> 32;
        }
        if (carry) {
            result_words[i++] = (uint32_t)carry;
        }
        size_t result_len = i;

        while (result_len > 1 && result_words[result_len - 1] == 0) {
            result_len--;
        }

        result = bsts_integer_finish_allocated_words(!result_sign, result_len, result_integer);
    } else {
        int cmp = compare_abs(left_operand.len, left_operand.words, right_operand.len, right_operand.words);
        if (cmp == 0) {
            result = bsts_integer_from_int(0);
        } else {
            BSTS_Int_Operand* larger;
            BSTS_Int_Operand* smaller;
            _Bool result_sign;
            if (cmp > 0) {
                larger = &left_operand;
                smaller = &right_operand;
                result_sign = left_operand.sign;
            } else {
                larger = &right_operand;
                smaller = &left_operand;
                result_sign = right_operand.sign;
            }

            size_t result_len = larger->len;
            BSTS_Integer* result_integer = bsts_integer_alloc(result_len);
            uint32_t* result_words = result_integer->words;

            int64_t borrow = 0;
            for (size_t i = 0; i < result_len; i++) {
                int64_t large_word = (int64_t)larger->words[i];
                int64_t small_word = (i < smaller->len) ? (int64_t)smaller->words[i] : 0;
                int64_t diff = large_word - small_word - borrow;
                if (diff < 0) {
                    diff += ((int64_t)1 << 32);
                    borrow = 1;
                } else {
                    borrow = 0;
                }
                result_words[i] = (uint32_t)(diff & UINT32_C(0xffffffff));
            }

            while (result_len > 1 && result_words[result_len - 1] == 0) {
                result_len--;
            }

            result = bsts_integer_finish_allocated_words(!result_sign, result_len, result_integer);
        }
    }

    return result;
}

BValue bsts_integer_add_slow(BValue l, BValue r) {
    _Bool l_is_small = IS_SMALL(l);
    _Bool r_is_small = IS_SMALL(r);

    if (l_is_small && r_is_small) {
        int64_t l_int = GET_SMALL_INT(l);
        int64_t r_int = GET_SMALL_INT(r);
        return bsts_integer_from_int64(l_int + r_int);
    }
#if defined(__SIZEOF_INT128__)
    if (!l_is_small && r_is_small && (GET_BIG_INT(l)->len <= 2U)) {
        return bsts_integer_from_i128(bsts_bigint_to_i128(GET_BIG_INT(l)) + (__int128)GET_SMALL_INT(r));
    }
    if (l_is_small && !r_is_small && (GET_BIG_INT(r)->len <= 2U)) {
        return bsts_integer_from_i128((__int128)GET_SMALL_INT(l) + bsts_bigint_to_i128(GET_BIG_INT(r)));
    }
#endif
    if (l == (BValue)PURE_VALUE_TAG) {
        // sub(x, y) is encoded as add(x, negate(y)), and in Bosatsu code
        // -y is encoded as 0 - y. We should have a negate in Predef, but don't currently.
        return r;
    }
    if (r == (BValue)PURE_VALUE_TAG) {
        return l;
    }

    // At least one operand is a big integer
    uint32_t left_temp[2];
    uint32_t right_temp[2];
    BSTS_Int_Operand left_operand;
    BSTS_Int_Operand right_operand;

    bsts_integer_load_op(l, left_temp, &left_operand);
    bsts_integer_load_op(r, right_temp, &right_operand);
    return bsts_integer_add_loaded(left_operand, right_operand);
}

BValue bsts_integer_sub_slow(BValue l, BValue r) {
    _Bool l_is_small = IS_SMALL(l);
    _Bool r_is_small = IS_SMALL(r);

    if (r == (BValue)PURE_VALUE_TAG) {
        return l;
    }
    if (l_is_small && r_is_small) {
        int64_t l_int = GET_SMALL_INT(l);
        int64_t r_int = GET_SMALL_INT(r);
        return bsts_integer_from_int64(l_int - r_int);
    }
#if defined(__SIZEOF_INT128__)
    if (!l_is_small && r_is_small && (GET_BIG_INT(l)->len <= 2U)) {
        return bsts_integer_from_i128(bsts_bigint_to_i128(GET_BIG_INT(l)) - (__int128)GET_SMALL_INT(r));
    }
    if (l_is_small && !r_is_small && (GET_BIG_INT(r)->len <= 2U)) {
        return bsts_integer_from_i128((__int128)GET_SMALL_INT(l) - bsts_bigint_to_i128(GET_BIG_INT(r)));
    }
#endif
    if (l == (BValue)PURE_VALUE_TAG) {
        return bsts_integer_negate(r);
    }
    if (r_is_small) {
        return bsts_integer_add(l, bsts_integer_from_int64(-GET_SMALL_INT(r)));
    }

    uint32_t left_temp[2];
    uint32_t right_temp[2];
    BSTS_Int_Operand left_operand;
    BSTS_Int_Operand right_operand;

    bsts_integer_load_op(l, left_temp, &left_operand);
    bsts_integer_load_op(r, right_temp, &right_operand);
    right_operand.sign = !right_operand.sign;
    return bsts_integer_add_loaded(left_operand, right_operand);
}

// Function to negate a BValue
BValue bsts_integer_negate(BValue v) {
    if (IS_SMALL(v)) {
        int64_t small = GET_SMALL_INT(v);
        return bsts_integer_from_int64(-small);
    } else {
        // Negate big integer
        BSTS_Integer* integer = GET_BIG_INT(v);
        // Check if the integer is zero
        _Bool is_zero = 1;
        for (size_t i = 0; i < integer->len; ++i) {
            if (integer->words[i] != 0) {
                is_zero = 0;
                break;
            }
        }
        if (is_zero) {
            // Zero remains zero when negated
            return bsts_integer_from_int(0);
        }
        // Create a new big integer with flipped sign

        // recall the sign is (-1)^sign, so to negate, pos = sign
        _Bool pos = integer->sign;
        return bsts_integer_from_words_copy(pos, integer->len, integer->words);
    }
}

BValue bsts_integer_not(BValue v) {
    if (IS_SMALL(v)) {
        return bsts_integer_from_int64(~GET_SMALL_INT(v));
    }
    return bsts_integer_sub(bsts_integer_from_int(-1), v);
}

// Divide a positive magnitude by a small positive uint32 divisor.
static uint32_t bigint_divide_by_u32(
    uint32_t* words,
    size_t len,
    uint32_t divisor,
    uint32_t* quotient_words,
    size_t* quotient_len_ptr) {
    uint64_t remainder = 0;
    for (size_t i = len; i > 0; i--) {
        uint64_t dividend = (remainder << 32) | words[i - 1];
        uint32_t quotient = (uint32_t)(dividend / divisor);
        remainder = dividend % divisor;
        quotient_words[i - 1] = quotient;
    }

    // Remove leading zeros
    size_t quotient_len = len;
    while (quotient_len > 0 && quotient_words[quotient_len - 1] == 0) {
        quotient_len--;
    }

    if (quotient_len_ptr) {
        *quotient_len_ptr = quotient_len;
    }

    return (uint32_t)remainder;
}

// &Integer -> String
BValue bsts_integer_to_string(BValue v) {
    if (IS_SMALL(v)) {
        int64_t value = GET_SMALL_INT(v);

        // Convert small integer to string
        char buffer[32]; // Enough for 64-bit integer
        int length = snprintf(buffer, sizeof(buffer), "%lld", (long long)value);

        if (length < 0) {
            // snprintf error
            perror("snprintf error in bsts_integer_to_string");
            abort();
        }

        return bsts_string_from_utf8_bytes_copy(length, buffer);
    } else {
        // Big integer
        BSTS_Integer* bigint = GET_BIG_INT(v);

        // Check for zero
        int is_zero = 1;
        for (size_t i = 0; i < bigint->len; i++) {
            if (bigint->words[i] != 0) {
                is_zero = 0;
                break;
            }
        }
        if (is_zero) {
            // Return "0"
            return bsts_string_from_utf8_bytes_static(1, "0");
        }

        // Estimate the maximum number of decimal digits.
        size_t bits = bigint->len * 32;
        size_t max_digits = (size_t)(bits * 0.30103) + 2; // +1 for sign, +1 for safety
        size_t max_chunks = (max_digits + 8U) / 9U;
        uint32_t* chunks = (uint32_t*)malloc(max_chunks * sizeof(uint32_t));
        if (chunks == NULL) {
            perror("failed to malloc chunks in bsts_integer_to_string");
            abort();
        }
        size_t chunk_count = 0;

        // Make a copy of the bigint words
        size_t len = bigint->len;
        uint32_t* words_copy = (uint32_t*)malloc(len * sizeof(uint32_t));
        if (words_copy == NULL) {
            // Memory allocation error
            free(chunks);
            perror("failed to malloc words_copy in bsts_integer_to_string");
            abort();
        }
        memcpy(words_copy, bigint->words, len * sizeof(uint32_t));

        uint32_t* quotient_words = (uint32_t*)malloc(len * sizeof(uint32_t));
        if (quotient_words == NULL) {
            // Memory allocation error
            free(chunks);
            free(words_copy);
            perror("failed to malloc quotient_words in bsts_integer_to_string");
            abort();
        }

        // Handle sign
        _Bool sign = bigint->sign;

        // Repeatedly divide by 1e9 to emit 9 decimal digits per step.
        const uint32_t decimal_chunk_base = UINT32_C(1000000000);
        while (len > 0) {
            size_t quotient_len = 0;
            uint32_t remainder =
                bigint_divide_by_u32(words_copy, len, decimal_chunk_base, quotient_words, &quotient_len);
            chunks[chunk_count++] = remainder;

            // Prepare for next iteration
            len = quotient_len;
            uint32_t* temp = words_copy;
            words_copy = quotient_words;
            quotient_words = temp;
        }

        // Free the last quotient_words
        free(quotient_words);

        char first_chunk_buf[16];
        int first_chunk_len = snprintf(
            first_chunk_buf,
            sizeof(first_chunk_buf),
            "%u",
            chunks[chunk_count - 1]);
        if (first_chunk_len < 0) {
            free(chunks);
            free(words_copy);
            perror("snprintf error in bsts_integer_to_string");
            abort();
        }

        size_t digit_count =
            (size_t)first_chunk_len + (chunk_count - 1U) * 9U + (sign ? 1U : 0U);
        BSTS_String* res = BSTS_PTR(BSTS_String, bsts_string_mut(digit_count));
        char* out = bsts_string_mut_data_ptr(res);
        size_t out_pos = 0;
        if (sign) {
            out[out_pos++] = '-';
        }
        memcpy(out + out_pos, first_chunk_buf, (size_t)first_chunk_len);
        out_pos += (size_t)first_chunk_len;

        for (size_t i = chunk_count - 1U; i > 0U; i--) {
            uint32_t chunk = chunks[i - 1U];
            for (int digit = 8; digit >= 0; digit--) {
                out[out_pos + (size_t)digit] = (char)('0' + (chunk % 10U));
                chunk /= 10U;
            }
            out_pos += 9U;
        }

        // Free temporary allocations
        free(chunks);
        free(words_copy);

        return BSTS_VALUE_FROM_PTR(res);
    }
}

// String -> Option[Integer]
BValue bsts_string_to_integer(BValue v) {
  BSTS_String_View view = bsts_string_view_ref(&v);
  size_t slen = view.len;
  const char* bytes = view.bytes;
  if (slen == 0) return bsts_option_none();

  size_t pos = 0;
  _Bool sign = 0;
  if (bytes[pos] == '-') {
    sign = 1;
    pos++;
    if (slen == 1) return bsts_option_none();
  }
  // at least 1 character

  size_t digit_count = slen - pos;
  size_t first_chunk_len = digit_count % 9U;
  if (first_chunk_len == 0U) first_chunk_len = 9U;

  int64_t acc = 0;
  _Bool use_big_acc = 0;
  BValue bacc = BSTS_BVALUE_NULL;
  BValue billion = bsts_integer_from_int(1000000000);

  while (pos < slen) {
    size_t chunk_len = (pos == (sign ? 1U : 0U)) ? first_chunk_len : 9U;
    uint32_t chunk = 0U;
    for (size_t i = 0; i < chunk_len; i++) {
      int32_t digit = (int32_t)(bytes[pos + i] - '0');
      if ((digit < 0) || (9 < digit)) return bsts_option_none();
      chunk = chunk * UINT32_C(10) + (uint32_t)digit;
    }

    if (!use_big_acc) {
      if (acc > (INT64_MAX - (int64_t)chunk) / INT64_C(1000000000)) {
        use_big_acc = 1;
        bacc = bsts_integer_from_int64(acc);
      } else {
        acc = acc * INT64_C(1000000000) + (int64_t)chunk;
        pos += chunk_len;
        continue;
      }
    }
    bacc = bsts_integer_add(bsts_integer_times(bacc, billion), bsts_integer_from_uint64((uint64_t)chunk));
    pos += chunk_len;
  }

  if (!use_big_acc) {
    return bsts_option_some(bsts_integer_from_int64(sign ? -acc : acc));
  }
  return bsts_option_some(sign ? bsts_integer_negate(bacc) : bacc);
}

// Function to convert sign-magnitude to two's complement representation
void sign_magnitude_to_twos_complement(_Bool sign, size_t len, uint32_t* words, uint32_t* result_words, size_t result_len) {
    memcpy(result_words, words, len * sizeof(uint32_t));
    for (size_t i = len; i < result_len; i++) {
        result_words[i] = 0;
    }
    if (sign == 1) {
        // Negative number
        // Invert all bits
        for (size_t i = 0; i < result_len; i++) {
            result_words[i] = ~result_words[i];
        }
        // Add 1
        uint64_t carry = 1;
        for (size_t i = 0; i < result_len; i++) {
            uint64_t sum = (uint64_t)result_words[i] + carry;
            result_words[i] = (uint32_t)(sum & 0xFFFFFFFF);
            carry = sum >> 32;
            if (carry == 0) {
                break;
            }
        }
    }
}

// Function to convert two's complement to sign-magnitude representation
void twos_complement_to_sign_magnitude(size_t len, const uint32_t* words, _Bool* sign, size_t* result_len, uint32_t* result_words) {
    // Determine sign from the most significant bit
    uint32_t msb = words[len - 1];
    if (msb & 0x80000000) {
        // Negative number
        *sign = 1;
        // Take two's complement to get magnitude
        uint32_t* temp_words = (uint32_t*)malloc(len * sizeof(uint32_t));
        if (temp_words == NULL) {
            *result_len = 0;
            return;
        }
        for (size_t i = 0; i < len; i++) {
            temp_words[i] = ~words[i];
        }
        // Add 1
        uint64_t carry = 1;
        for (size_t i = 0; i < len; i++) {
            uint64_t sum = (uint64_t)temp_words[i] + carry;
            temp_words[i] = (uint32_t)(sum & 0xFFFFFFFF);
            carry = sum >> 32;
            if (carry == 0) {
                break;
            }
        }
        // Remove leading zeros
        size_t mag_len = len;
        while (mag_len > 1 && temp_words[mag_len - 1] == 0) {
            mag_len--;
        }
        memcpy(result_words, temp_words, mag_len * sizeof(uint32_t));
        *result_len = mag_len;
        free(temp_words);
    } else {
        // Positive number
        *sign = 0;
        size_t mag_len = len;
        while (mag_len > 1 && words[mag_len - 1] == 0) {
            mag_len--;
        }
        memcpy(result_words, words, mag_len * sizeof(uint32_t));
        *result_len = mag_len;
    }
}

void bsts_integer_small_to_twos(int64_t value, uint32_t* target, size_t max_len) {
  uint64_t bits = (uint64_t)value;
  if (max_len > 0) {
    target[0] = (uint32_t)(bits & UINT32_C(0xffffffff));
  }
  if (max_len > 1) {
    target[1] = (uint32_t)((bits >> 32) & UINT32_C(0xffffffff));
  }
  uint32_t fill = (value < 0) ? UINT32_C(0xffffffff) : UINT32_C(0x00000000);
  for (size_t i = 2; i < max_len; i++) {
    target[i] = fill;
  }
}

static BValue bsts_integer_from_twos_view(size_t max_len, const uint32_t* result_twos) {
    // Convert result from two's complement to sign-magnitude
    _Bool result_sign;
    size_t result_len = max_len;
    BSTS_Integer* result = bsts_integer_alloc(max_len);
    twos_complement_to_sign_magnitude(max_len, result_twos, &result_sign, &result_len, result->words);

    // Canonicalize to immediate if the normalized magnitude fits 63 bits.
    BValue maybe = bsts_maybe_small_int_words(!result_sign, result_len, result->words);
    if (maybe) {
      return maybe;
    }
    result->len = result_len;
    result->sign = result_sign;
    return BSTS_VALUE_FROM_PTR(result);
}

BValue bsts_integer_from_twos(size_t max_len, uint32_t* result_twos) {
    BValue result = bsts_integer_from_twos_view(max_len, result_twos);
    free(result_twos);
    return result;
}

static inline uint64_t bsts_load_u64_chunk(const uint32_t* words, size_t pair_index) {
    uint64_t chunk;
    memcpy(&chunk, words + (pair_index * 2U), sizeof(chunk));
    return chunk;
}

static inline void bsts_store_u64_chunk(uint32_t* words, size_t pair_index, uint64_t chunk) {
    memcpy(words + (pair_index * 2U), &chunk, sizeof(chunk));
}

static BValue bsts_integer_bitwise_positive_bigints(const BSTS_Integer* left, const BSTS_Integer* right, int op) {
    size_t min_len = (left->len < right->len) ? left->len : right->len;
    size_t result_len = (op == '&')
        ? min_len
        : ((left->len > right->len) ? left->len : right->len);

    if (op != '|') {
        size_t max_len = (left->len > right->len) ? left->len : right->len;
        _Bool maybe_small = 1;
        for (size_t i = max_len; i > 2U; i--) {
            size_t idx = i - 1U;
            uint32_t left_word = (idx < left->len) ? left->words[idx] : 0U;
            uint32_t right_word = (idx < right->len) ? right->words[idx] : 0U;
            uint32_t result_word = (op == '&') ? (left_word & right_word) : (left_word ^ right_word);
            if (result_word != 0U) {
                maybe_small = 0;
                break;
            }
        }
        if (maybe_small) {
            uint32_t small_words[2] = { 0U, 0U };
            for (size_t i = 0; i < 2U; i++) {
                uint32_t left_word = (i < left->len) ? left->words[i] : 0U;
                uint32_t right_word = (i < right->len) ? right->words[i] : 0U;
                small_words[i] = (op == '&') ? (left_word & right_word) : (left_word ^ right_word);
            }
            BValue maybe = bsts_maybe_small_int_words(1, 2U, small_words);
            if (maybe != BSTS_BVALUE_NULL) {
                return maybe;
            }
        }
    }

    BSTS_Integer* result_integer = bsts_integer_alloc(result_len);
    uint32_t* result_words = result_integer->words;
    if (result_len >= 8U) {
        size_t pair_count = min_len / 2U;
        for (size_t i = 0; i < pair_count; i++) {
            uint64_t left_chunk = bsts_load_u64_chunk(left->words, i);
            uint64_t right_chunk = bsts_load_u64_chunk(right->words, i);
            uint64_t result_chunk;
            switch (op) {
                case '&':
                    result_chunk = left_chunk & right_chunk;
                    break;
                case '|':
                    result_chunk = left_chunk | right_chunk;
                    break;
                default:
                    result_chunk = left_chunk ^ right_chunk;
                    break;
            }
            bsts_store_u64_chunk(result_words, i, result_chunk);
        }

        size_t tail_start = pair_count * 2U;
        for (size_t i = tail_start; i < min_len; i++) {
            switch (op) {
                case '&':
                    result_words[i] = left->words[i] & right->words[i];
                    break;
                case '|':
                    result_words[i] = left->words[i] | right->words[i];
                    break;
                default:
                    result_words[i] = left->words[i] ^ right->words[i];
                    break;
            }
        }

        if (op != '&') {
            const BSTS_Integer* longer = (left->len >= right->len) ? left : right;
            for (size_t i = min_len; i < result_len; i++) {
                result_words[i] = longer->words[i];
            }
        }
    } else {
        for (size_t i = 0; i < min_len; i++) {
            switch (op) {
                case '&':
                    result_words[i] = left->words[i] & right->words[i];
                    break;
                case '|':
                    result_words[i] = left->words[i] | right->words[i];
                    break;
                default:
                    result_words[i] = left->words[i] ^ right->words[i];
                    break;
            }
        }

        if (op != '&') {
            const BSTS_Integer* longer = (left->len >= right->len) ? left : right;
            for (size_t i = min_len; i < result_len; i++) {
                result_words[i] = longer->words[i];
            }
        }
    }

    return bsts_integer_finish_allocated_words(1, result_len, result_integer);
}

// Function to perform bitwise AND on two BValues
BValue bsts_integer_and(BValue l, BValue r) {
    _Bool l_is_small = IS_SMALL(l);
    _Bool r_is_small = IS_SMALL(r);

    if (l_is_small && r_is_small) {
      int64_t lv = GET_SMALL_INT(l);
      int64_t rv = GET_SMALL_INT(r);
      return bsts_integer_from_int64(lv & rv);
    }
    if (l_is_small) {
      int64_t lv = GET_SMALL_INT(l);
      if (lv == 0) return l;
      if (lv == -1) return r;
    }
    if (r_is_small) {
      int64_t rv = GET_SMALL_INT(r);
      if (rv == 0) return r;
      if (rv == -1) return l;
    }
    if (!l_is_small && !r_is_small) {
        BSTS_Integer* l_big = GET_BIG_INT(l);
        BSTS_Integer* r_big = GET_BIG_INT(r);
        if (!l_big->sign && !r_big->sign) {
            return bsts_integer_bitwise_positive_bigints(l_big, r_big, '&');
        }
    }
    // Determine maximum length in words
    // we need to leave space for maybe 1 extra word if we have -MAX
    size_t l_len = l_is_small ? bsts_small_twos_word_len(GET_SMALL_INT(l)) : (GET_BIG_INT(l)->len + 1);
    size_t r_len = r_is_small ? bsts_small_twos_word_len(GET_SMALL_INT(r)) : (GET_BIG_INT(r)->len + 1);
    size_t max_len = (l_len > r_len) ? l_len : r_len;

    // Ensure at least one word
    if (max_len == 0) {
        max_len = 1;
    }

    BSTS_Word_Buffer l_twos_buffer;
    BSTS_Word_Buffer r_twos_buffer;
    BSTS_Word_Buffer result_twos_buffer;
    bsts_word_buffer_init(&l_twos_buffer, max_len, 1, "failed to alloc l_twos in bsts_integer_and");
    bsts_word_buffer_init(&r_twos_buffer, max_len, 1, "failed to alloc r_twos in bsts_integer_and");
    bsts_word_buffer_init(&result_twos_buffer, max_len, 0, "failed to alloc result_twos in bsts_integer_and");
    uint32_t* l_twos = l_twos_buffer.words;
    uint32_t* r_twos = r_twos_buffer.words;
    uint32_t* result_twos = result_twos_buffer.words;

    // Convert left operand to two's complement
    if (l_is_small) {
        bsts_integer_small_to_twos(GET_SMALL_INT(l), l_twos, max_len);
    } else {
        BSTS_Integer* l_big = GET_BIG_INT(l);
        sign_magnitude_to_twos_complement(l_big->sign, l_big->len, l_big->words, l_twos, max_len);
    }

    // Convert right operand to two's complement
    if (r_is_small) {
        bsts_integer_small_to_twos(GET_SMALL_INT(r), r_twos, max_len);
    } else {
        BSTS_Integer* r_big = GET_BIG_INT(r);
        sign_magnitude_to_twos_complement(r_big->sign, r_big->len, r_big->words, r_twos, max_len);
    }

    // Perform bitwise AND
    for (size_t i = 0; i < max_len; i++) {
        result_twos[i] = l_twos[i] & r_twos[i];
    }

    bsts_word_buffer_release(&l_twos_buffer);
    bsts_word_buffer_release(&r_twos_buffer);

    BValue result = bsts_integer_from_twos_view(max_len, result_twos);
    bsts_word_buffer_release(&result_twos_buffer);
    return result;
}

// Function to multiply two BValues
BValue bsts_integer_times_slow(BValue left, BValue right) {
    _Bool left_is_small = IS_SMALL(left);
    _Bool right_is_small = IS_SMALL(right);

    if (left_is_small && right_is_small) {
        int64_t l_int = GET_SMALL_INT(left);
        int64_t r_int = GET_SMALL_INT(right);
#if defined(__SIZEOF_INT128__)
        __int128 wide = ((__int128)l_int) * ((__int128)r_int);
        if ((wide >= (__int128)BSTS_SMALL_INT_MIN) && (wide <= (__int128)BSTS_SMALL_INT_MAX)) {
            return bsts_small_int_from_int64_unchecked((int64_t)wide);
        }
        unsigned __int128 mag = (wide < 0) ? (unsigned __int128)(-wide) : (unsigned __int128)wide;
        uint32_t words[4] = { 0, 0, 0, 0 };
        size_t size = 0;
        while (mag != 0) {
            words[size++] = (uint32_t)(mag & UINT32_C(0xffffffff));
            mag >>= 32;
        }
        if (size == 0) {
            words[0] = 0;
            size = 1;
        }
        return bsts_integer_from_words_copy(wide >= 0, size, words);
#else
        int64_t result = 0;
        if (!bsts_mul_i64_overflow(l_int, r_int, &result)) {
            return bsts_integer_from_int64(result);
        }

        uint32_t left_words[2];
        uint32_t right_words[2];
        size_t left_len = bsts_u64_to_words(bsts_abs_i64(l_int), left_words);
        size_t right_len = bsts_u64_to_words(bsts_abs_i64(r_int), right_words);
        uint32_t result_words[4] = { 0, 0, 0, 0 };
        size_t result_len = left_len + right_len;
        for (size_t i = 0; i < left_len; i++) {
            uint64_t carry = 0;
            uint64_t a = left_words[i];
            for (size_t j = 0; j < right_len; j++) {
                uint64_t b = right_words[j];
                uint64_t sum = (uint64_t)result_words[i + j] + a * b + carry;
                result_words[i + j] = (uint32_t)(sum & UINT32_C(0xffffffff));
                carry = sum >> 32;
            }
            result_words[i + right_len] += (uint32_t)carry;
        }
        while ((result_len > 1) && (result_words[result_len - 1] == 0U)) {
            result_len--;
        }
        return bsts_integer_from_words_copy((l_int < 0) == (r_int < 0), result_len, result_words);
#endif
    }

    if (left_is_small) {
      int64_t lv = GET_SMALL_INT(left);
      if (lv == 0) return bsts_integer_from_int(0);
      if (lv == 1) return right;
      if (lv == -1) return bsts_integer_negate(right);
    }
    if (right_is_small) {
      int64_t rv = GET_SMALL_INT(right);
      if (rv == 0) return bsts_integer_from_int(0);
      if (rv == 1) return left;
      if (rv == -1) return bsts_integer_negate(left);
    }

    // At least one operand is big integer.
    uint32_t left_temp[2];
    uint32_t right_temp[2];
    BSTS_Int_Operand l_operand;
    BSTS_Int_Operand r_operand;

    bsts_integer_load_op(left, left_temp, &l_operand);
    bsts_integer_load_op(right, right_temp, &r_operand);

    size_t result_len = l_operand.len + r_operand.len;
    BSTS_Integer* result_integer = bsts_integer_alloc(result_len);
    uint32_t* result_words = result_integer->words;
    memset(result_words, 0, result_len * sizeof(uint32_t));

    for (size_t i = 0; i < l_operand.len; i++) {
        uint64_t carry = 0;
        uint64_t a = l_operand.words[i];
        for (size_t j = 0; j < r_operand.len; j++) {
            uint64_t b = r_operand.words[j];
            uint64_t sum = (uint64_t)result_words[i + j] + a * b + carry;
            result_words[i + j] = (uint32_t)(sum & UINT32_C(0xffffffff));
            carry = sum >> 32;
        }
        result_words[i + r_operand.len] += (uint32_t)carry;
    }

    _Bool result_sign = !(l_operand.sign == r_operand.sign);
    while (result_len > 1 && result_words[result_len - 1] == 0) {
        result_len--;
    }

    return bsts_integer_finish_allocated_words(!result_sign, result_len, result_integer);
}

// Function to perform bitwise OR on two BValues
BValue bsts_integer_or(BValue l, BValue r) {
    _Bool l_is_small = IS_SMALL(l);
    _Bool r_is_small = IS_SMALL(r);
    if (l_is_small && r_is_small) {
      int64_t lv = GET_SMALL_INT(l);
      int64_t rv = GET_SMALL_INT(r);
      return bsts_integer_from_int64(lv | rv);
    }
    if (l_is_small) {
      int64_t lv = GET_SMALL_INT(l);
      if (lv == 0) return r;
      if (lv == -1) return l;
    }
    if (r_is_small) {
      int64_t rv = GET_SMALL_INT(r);
      if (rv == 0) return l;
      if (rv == -1) return r;
    }
    if (!l_is_small && !r_is_small) {
        BSTS_Integer* l_big = GET_BIG_INT(l);
        BSTS_Integer* r_big = GET_BIG_INT(r);
        if (!l_big->sign && !r_big->sign) {
            return bsts_integer_bitwise_positive_bigints(l_big, r_big, '|');
        }
    }

    // Determine maximum length in words
    // we need to leave space for maybe 1 extra word if we have -MAX
    size_t l_len = l_is_small ? bsts_small_twos_word_len(GET_SMALL_INT(l)) : (GET_BIG_INT(l)->len + 1);
    size_t r_len = r_is_small ? bsts_small_twos_word_len(GET_SMALL_INT(r)) : (GET_BIG_INT(r)->len + 1);
    size_t max_len = (l_len > r_len) ? l_len : r_len;

    // Ensure at least one word
    if (max_len == 0) {
        max_len = 1;
    }

    BSTS_Word_Buffer l_twos_buffer;
    BSTS_Word_Buffer r_twos_buffer;
    BSTS_Word_Buffer result_twos_buffer;
    bsts_word_buffer_init(&l_twos_buffer, max_len, 1, "failed to alloc l_twos in bsts_integer_or");
    bsts_word_buffer_init(&r_twos_buffer, max_len, 1, "failed to alloc r_twos in bsts_integer_or");
    bsts_word_buffer_init(&result_twos_buffer, max_len, 0, "failed to alloc result_twos in bsts_integer_or");
    uint32_t* l_twos = l_twos_buffer.words;
    uint32_t* r_twos = r_twos_buffer.words;
    uint32_t* result_twos = result_twos_buffer.words;

    // Convert left operand to two's complement
    if (l_is_small) {
        bsts_integer_small_to_twos(GET_SMALL_INT(l), l_twos, max_len);
    } else {
        BSTS_Integer* l_big = GET_BIG_INT(l);
        sign_magnitude_to_twos_complement(l_big->sign, l_big->len, l_big->words, l_twos, max_len);
    }

    // Convert right operand to two's complement
    if (r_is_small) {
        bsts_integer_small_to_twos(GET_SMALL_INT(r), r_twos, max_len);
    } else {
        BSTS_Integer* r_big = GET_BIG_INT(r);
        sign_magnitude_to_twos_complement(r_big->sign, r_big->len, r_big->words, r_twos, max_len);
    }

    // Perform bitwise OR
    for (size_t i = 0; i < max_len; i++) {
        result_twos[i] = l_twos[i] | r_twos[i];
    }

    bsts_word_buffer_release(&l_twos_buffer);
    bsts_word_buffer_release(&r_twos_buffer);

    BValue result = bsts_integer_from_twos_view(max_len, result_twos);
    bsts_word_buffer_release(&result_twos_buffer);
    return result;
}

// Function to perform bitwise XOR on two BValues
BValue bsts_integer_xor(BValue l, BValue r) {
    _Bool l_is_small = IS_SMALL(l);
    _Bool r_is_small = IS_SMALL(r);
    if (l_is_small && r_is_small) {
      int64_t lv = GET_SMALL_INT(l);
      int64_t rv = GET_SMALL_INT(r);
      return bsts_integer_from_int64(lv ^ rv);
    }
    if (l_is_small) {
      int64_t lv = GET_SMALL_INT(l);
      if (lv == 0) return r;
      if (lv == -1) return bsts_integer_not(r);
    }
    if (r_is_small) {
      int64_t rv = GET_SMALL_INT(r);
      if (rv == 0) return l;
      if (rv == -1) return bsts_integer_not(l);
    }
    if (!l_is_small && !r_is_small) {
        BSTS_Integer* l_big = GET_BIG_INT(l);
        BSTS_Integer* r_big = GET_BIG_INT(r);
        if (!l_big->sign && !r_big->sign) {
            return bsts_integer_bitwise_positive_bigints(l_big, r_big, '^');
        }
    }

    // Determine maximum length in words
    // we need to leave space for maybe 1 extra word if we have -MAX
    size_t l_len = l_is_small ? bsts_small_twos_word_len(GET_SMALL_INT(l)) : (GET_BIG_INT(l)->len + 1);
    size_t r_len = r_is_small ? bsts_small_twos_word_len(GET_SMALL_INT(r)) : (GET_BIG_INT(r)->len + 1);
    size_t max_len = (l_len > r_len) ? l_len : r_len;

    // Ensure at least one word
    if (max_len == 0) {
        max_len = 1;
    }

    BSTS_Word_Buffer l_twos_buffer;
    BSTS_Word_Buffer r_twos_buffer;
    BSTS_Word_Buffer result_twos_buffer;
    bsts_word_buffer_init(&l_twos_buffer, max_len, 1, "failed to alloc l_twos in bsts_integer_xor");
    bsts_word_buffer_init(&r_twos_buffer, max_len, 1, "failed to alloc r_twos in bsts_integer_xor");
    bsts_word_buffer_init(&result_twos_buffer, max_len, 0, "failed to alloc result_twos in bsts_integer_xor");
    uint32_t* l_twos = l_twos_buffer.words;
    uint32_t* r_twos = r_twos_buffer.words;
    uint32_t* result_twos = result_twos_buffer.words;

    // Convert left operand to two's complement
    if (l_is_small) {
        bsts_integer_small_to_twos(GET_SMALL_INT(l), l_twos, max_len);
    } else {
        BSTS_Integer* l_big = GET_BIG_INT(l);
        sign_magnitude_to_twos_complement(l_big->sign, l_big->len, l_big->words, l_twos, max_len);
    }

    // Convert right operand to two's complement
    if (r_is_small) {
        bsts_integer_small_to_twos(GET_SMALL_INT(r), r_twos, max_len);
    } else {
        BSTS_Integer* r_big = GET_BIG_INT(r);
        sign_magnitude_to_twos_complement(r_big->sign, r_big->len, r_big->words, r_twos, max_len);
    }

    // Perform bitwise XOR
    for (size_t i = 0; i < max_len; i++) {
        result_twos[i] = l_twos[i] ^ r_twos[i];
    }

    bsts_word_buffer_release(&l_twos_buffer);
    bsts_word_buffer_release(&r_twos_buffer);

    BValue result = bsts_integer_from_twos_view(max_len, result_twos);
    bsts_word_buffer_release(&result_twos_buffer);
    return result;
}

// Function to compare two BValues
// (&Integer, &Integer) -> Integer
int bsts_integer_cmp_slow(BValue l, BValue r) {
    if (l == r) {
      // this is either same pointer or same packed value
      return 0;
    }
    _Bool l_is_small = IS_SMALL(l);
    _Bool r_is_small = IS_SMALL(r);

    if (l_is_small && r_is_small) {
        // Both are small integers, but not equal (we already compared)
        int64_t l_int = GET_SMALL_INT(l);
        int64_t r_int = GET_SMALL_INT(r);
        return (l_int < r_int) ? -1 : 1;
    } else if (!l_is_small && !r_is_small) {
        // Both are big integers
        BSTS_Integer* l_big = GET_BIG_INT(l);
        BSTS_Integer* r_big = GET_BIG_INT(r);

        // Compare signs
        if (l_big->sign != r_big->sign) {
            // If signs differ, the positive one is greater
            return l_big->sign ? -1 : 1;
        }

        // Signs are the same, compare magnitudes
        if (l_big->len != r_big->len) {
            if (l_big->len > r_big->len)
                return l_big->sign ? -1 : 1;
            else
                return l_big->sign ? 1 : -1;
        } else {
            // Same length, compare words from most significant to least significant
            for (size_t i = l_big->len; i > 0; i--) {
                uint32_t l_word = l_big->words[i - 1];
                uint32_t r_word = r_big->words[i - 1];
                if (l_word != r_word) {
                    if (l_word > r_word)
                        return l_big->sign ? -1 : 1;
                    else
                        return l_big->sign ? 1 : -1;
                }
            }
            // All words are equal
            return 0;
        }
    } else {
        // One is small, one is big
        // Ensure 'l' is the big integer
        if (l_is_small) {
            // Negate the result
            int rev_cmp = bsts_integer_cmp(r, l);
            return -rev_cmp;
        }

        // Now 'l' is big, 'r' is small
        int64_t r_int = GET_SMALL_INT(r);
        BSTS_Integer* l_big = GET_BIG_INT(l);

        // Compare signs
        _Bool l_sign = l_big->sign;
        _Bool r_sign = (r_int < 0) ? 1 : 0;

        if (l_sign != r_sign) {
            return l_sign ? -1 : 1;
        }
        uint32_t buffer[2];
        BSTS_Int_Operand operand;
        bsts_load_op_from_small(r_int, buffer, &operand);

        if (l_big->len != operand.len) {
            if (l_big->len > operand.len)
                return l_sign ? -1 : 1;
            else
                return l_sign ? 1 : -1;
        } else {
            // Lengths are equal, compare words
            // Compare words from most significant to least significant
            for (size_t i = l_big->len; i > 0; i--) {
                uint32_t l_word = l_big->words[i - 1];
                uint32_t r_word = operand.words[i - 1];
                if (l_word != r_word) {
                    if (l_word > r_word)
                        return l_sign ? -1 : 1;
                    else
                        return l_sign ? 1 : -1;
                }
            }
            // All words are equal
            return 0;
        }
    }
}

// &Integer -> bool
_Bool bsts_integer_lt_zero(BValue v) {
  if (IS_SMALL(v)) {
    return GET_SMALL_INT(v) < 0;
  }
  else {
    BSTS_Integer* vint = GET_BIG_INT(v);
    return vint->sign;
  }
}

static BValue bsts_integer_shift_left_loaded(BSTS_Int_Operand operand, uint64_t shift_abs_u64) {
    uint64_t word_shift_u64 = shift_abs_u64 / 32U;
    size_t bit_shift = (size_t)(shift_abs_u64 % 32U);

    if (word_shift_u64 > (uint64_t)(SIZE_MAX - operand.len - 1U)) {
        perror("shift amount too large in bsts_integer_shift_left_loaded");
        abort();
    }
    size_t word_shift = (size_t)word_shift_u64;

    size_t result_len = operand.len + word_shift + 1U;
    if (result_len > (SIZE_MAX / sizeof(uint32_t))) {
        perror("shift allocation too large in bsts_integer_shift_left_loaded");
        abort();
    }

    BSTS_Integer* result_integer = bsts_integer_alloc(result_len);
    uint32_t* result_words = result_integer->words;
    memset(result_words, 0, result_len * sizeof(uint32_t));

    uint64_t carry = 0U;
    for (size_t i = 0; i < operand.len; i++) {
        uint64_t shifted = ((uint64_t)operand.words[i] << bit_shift) | carry;
        result_words[i + word_shift] = (uint32_t)(shifted & UINT32_C(0xffffffff));
        carry = shifted >> 32;
    }
    result_words[operand.len + word_shift] = (uint32_t)carry;

    return bsts_integer_finish_allocated_words(!operand.sign, result_len, result_integer);
}

static BValue bsts_integer_shift_right_positive_loaded(BSTS_Int_Operand operand, uint64_t shift_abs_u64) {
    uint64_t word_shift_u64 = shift_abs_u64 / 32U;
    size_t bit_shift = (size_t)(shift_abs_u64 % 32U);

    if (word_shift_u64 >= (uint64_t)operand.len) {
        return bsts_integer_from_int(0);
    }

    size_t word_shift = (size_t)word_shift_u64;
    size_t result_len = operand.len - word_shift;

    if (result_len <= 2U) {
        uint32_t result_words[2] = { 0U, 0U };
        if (bit_shift == 0U) {
            for (size_t i = 0; i < result_len; i++) {
                result_words[i] = operand.words[i + word_shift];
            }
        } else {
            for (size_t i = 0; i < result_len; i++) {
                uint64_t low = operand.words[i + word_shift];
                uint64_t high =
                    (i + word_shift + 1U < operand.len) ? operand.words[i + word_shift + 1U] : UINT64_C(0);
                uint64_t combined = (high << 32U) | low;
                result_words[i] = (uint32_t)((combined >> bit_shift) & UINT32_C(0xffffffff));
            }
        }
        {
            BValue maybe = bsts_maybe_small_int_words(1, result_len, result_words);
            if (maybe != BSTS_BVALUE_NULL) {
                return maybe;
            }
        }
    }

    BSTS_Integer* result_integer = bsts_integer_alloc(result_len);
    uint32_t* result_words = result_integer->words;

    if (bit_shift == 0U) {
        for (size_t i = 0; i < result_len; i++) {
            result_words[i] = operand.words[i + word_shift];
        }
    } else {
        for (size_t i = 0; i < result_len; i++) {
            uint64_t low = operand.words[i + word_shift];
            uint64_t high =
                (i + word_shift + 1U < operand.len) ? operand.words[i + word_shift + 1U] : UINT64_C(0);
            uint64_t combined = (high << 32U) | low;
            result_words[i] = (uint32_t)((combined >> bit_shift) & UINT32_C(0xffffffff));
        }
    }

    return bsts_integer_finish_allocated_words(1, result_len, result_integer);
}

static BValue bsts_integer_shift_twos(BValue l, int64_t shift_amount) {
    _Bool l_is_small = IS_SMALL(l);
    size_t l_len = l_is_small ? bsts_small_twos_word_len(GET_SMALL_INT(l)) : (GET_BIG_INT(l)->len + 1);
    BSTS_Word_Buffer l_twos_buffer;
    bsts_word_buffer_init(&l_twos_buffer, l_len, 1, "failed to alloc l_twos in bsts_integer_shift_left");
    uint32_t* l_twos = l_twos_buffer.words;
    // Convert left operand to two's complement
    if (l_is_small) {
        bsts_integer_small_to_twos(GET_SMALL_INT(l), l_twos, l_len);
    } else {
        BSTS_Integer* l_big = GET_BIG_INT(l);
        sign_magnitude_to_twos_complement(l_big->sign, l_big->len, l_big->words, l_twos, l_len);
    }

    // Determine direction of shift
    _Bool shift_left = shift_amount > 0;
    uint64_t shift_abs_u64 = shift_left ? (uint64_t)shift_amount : bsts_abs_i64(shift_amount);

    // Perform shifting on operand.words
    if (shift_left) {
        // Left shift
        uint64_t word_shift_u64 = shift_abs_u64 / 32U;
        size_t bit_shift = (size_t)(shift_abs_u64 % 32U);

        if (word_shift_u64 > (uint64_t)(SIZE_MAX - l_len - 1U)) {
            bsts_word_buffer_release(&l_twos_buffer);
            perror("shift amount too large in bsts_integer_shift_left");
            abort();
        }
        size_t word_shift = (size_t)word_shift_u64;

        size_t new_len = l_len + word_shift + 1; // +1 for possible carry
        if (new_len > (SIZE_MAX / sizeof(uint32_t))) {
            bsts_word_buffer_release(&l_twos_buffer);
            perror("shift allocation too large in bsts_integer_shift_left");
            abort();
        }
        BSTS_Word_Buffer new_words_buffer;
        bsts_word_buffer_init(&new_words_buffer, new_len, 1, "failed to alloc new_words in bsts_integer_shift_left");
        uint32_t* new_words = new_words_buffer.words;

        // Shift bits
        uint64_t carry = 0;

        for (size_t i = 0; i < l_len; i++) {
            uint64_t shifted = ((uint64_t)l_twos[i] << bit_shift) | carry;
            new_words[i + word_shift] = (uint32_t)(shifted & 0xFFFFFFFF);
            carry = shifted >> 32;
        }
        // make sure the top bits are negative
        uint32_t high_bits =
            bsts_integer_lt_zero(l)
                ? ((UINT32_C(0xffffffff) >> bit_shift) << bit_shift)
                : UINT32_C(0x00000000);
        new_words[l_len + word_shift] = ((uint32_t)carry) | high_bits;

        bsts_word_buffer_release(&l_twos_buffer);
        BValue result = bsts_integer_from_twos_view(new_len, new_words);
        bsts_word_buffer_release(&new_words_buffer);
        return result;
    } else {
        // Right shift
        uint64_t word_shift_u64 = shift_abs_u64 / 32U;
        size_t bit_shift = (size_t)(shift_abs_u64 % 32U);

        if (word_shift_u64 >= l_len) {
            // All bits are shifted out
            if (bsts_integer_lt_zero(l)) {
                // Negative number, result is -1
                bsts_word_buffer_release(&l_twos_buffer);
                return bsts_integer_from_int(-1);
            } else {
                // Positive number, result is 0
                bsts_word_buffer_release(&l_twos_buffer);
                return bsts_integer_from_int(0);
            }
        }

        size_t word_shift = (size_t)word_shift_u64;
        size_t new_len = l_len - word_shift;
        BSTS_Word_Buffer new_words_buffer;
        bsts_word_buffer_init(&new_words_buffer, new_len, 1, "failed to alloc new_words in bsts_integer_shift_left");
        uint32_t* new_words = new_words_buffer.words;

        _Bool operand_sign = bsts_integer_lt_zero(l);
        uint32_t sign_extension =
            operand_sign ? UINT32_C(0xffffffff) : UINT32_C(0x00000000);

        for (size_t i = 0; i < new_len; i++) {
            uint64_t high = (i + word_shift + 1 < l_len) ? l_twos[i + word_shift + 1] : sign_extension;
            uint64_t low = l_twos[i + word_shift];
            uint64_t combined = (high << 32) | low;
            new_words[i] = (uint32_t)((combined >> bit_shift) & 0xFFFFFFFF);
        }

        bsts_word_buffer_release(&l_twos_buffer);
        BValue result = bsts_integer_from_twos_view(new_len, new_words);
        bsts_word_buffer_release(&new_words_buffer);
        return result;
    }
}

// Shift l left by r bits, or right by -r bits when r < 0, rounding toward
// negative infinity. Shifting 0, and every right shift, has a value whatever
// the count. A left shift of a nonzero value by r needs about r bits, so one
// too large for memory aborts, as any allocation that fails does.
BValue bsts_integer_shift_left(BValue l, BValue r) {
    if (IS_SMALL(l) && (GET_SMALL_INT(l) == 0)) {
        return l;
    }

    if (!IS_SMALL(r)) {
        // a count too large for a small int
        if (bsts_integer_lt_zero(r)) {
            // a right shift past every bit of l leaves its sign
            return bsts_integer_from_int(bsts_integer_lt_zero(l) ? -1 : 0);
        }
        fprintf(stderr, "shift_left_Int: shifting a nonzero Int left by a count this large needs more memory than exists\n");
        abort();
    }

    // Get the shift amount
    int64_t shift_amount = GET_SMALL_INT(r);

    // If shift_amount is zero, return l as is
    if (shift_amount == 0) {
        return l;
    }

    if (shift_amount > 0) {
        if (IS_SMALL(l)) {
            int64_t small = GET_SMALL_INT(l);
            if (small >= 0) {
                uint64_t shift_abs_u64 = (uint64_t)shift_amount;
                if (shift_abs_u64 < 63U &&
                    (uint64_t)small <= ((uint64_t)BSTS_SMALL_INT_MAX >> (size_t)shift_abs_u64)) {
                    return bsts_small_int_from_int64_unchecked(small << (size_t)shift_abs_u64);
                }
            }
        }

        uint32_t temp[2];
        BSTS_Int_Operand operand;
        bsts_integer_load_op(l, temp, &operand);
        return bsts_integer_shift_left_loaded(operand, (uint64_t)shift_amount);
    }

    if (!bsts_integer_lt_zero(l)) {
        if (IS_SMALL(l)) {
            int64_t small = GET_SMALL_INT(l);
            uint64_t shift_abs_u64 = bsts_abs_i64(shift_amount);
            if (shift_abs_u64 >= 63U) {
                return bsts_integer_from_int(0);
            }
            return bsts_small_int_from_int64_unchecked(small >> (size_t)shift_abs_u64);
        }

        uint32_t temp[2];
        BSTS_Int_Operand operand;
        bsts_integer_load_op(l, temp, &operand);
        return bsts_integer_shift_right_positive_loaded(operand, bsts_abs_i64(shift_amount));
    }

    return bsts_integer_shift_twos(l, shift_amount);
}

// Number of bits differing from the sign bit in two's complement representation.
BValue bsts_integer_popcount(BValue v) {
    uint64_t total = 0U;
    if (IS_SMALL(v)) {
      int64_t small = GET_SMALL_INT(v);
      if (small >= 0) {
        total = bsts_popcount_u64((uint64_t)small);
      } else {
        total = bsts_popcount_u64((uint64_t)(~small));
      }
      return bsts_integer_from_uint64(total);
    }

    BSTS_Integer* integer = GET_BIG_INT(v);
    if (!integer->sign) {
      for (size_t i = 0; i < integer->len; i++) {
        total += (uint64_t)bsts_popcount_u32(integer->words[i]);
      }
    } else {
      // For negative values x, popcount(x) = popcount(~x) = popcount((-x) - 1).
      _Bool borrow = 1;
      for (size_t i = 0; i < integer->len; i++) {
        uint32_t word = integer->words[i];
        uint32_t adjusted;
        if (borrow) {
          if (word == 0U) {
            adjusted = UINT32_C(0xffffffff);
          } else {
            adjusted = word - 1U;
            borrow = 0;
          }
        } else {
          adjusted = word;
        }
        total += (uint64_t)bsts_popcount_u32(adjusted);
      }
    }
    return bsts_integer_from_uint64(total);
}

typedef struct {
  BValue div;
  BValue mod;
} BSTS_Int_Div_Mod;

// returns left - prod * right
BValue bsts_integer_diff_prod(BSTS_Int_Operand left, uint64_t prod, BSTS_Int_Operand right) {
    // TODO: we could this in one step and allocate one time
    BValue li = bsts_integer_from_words_copy(1, left.len, left.words);
    BValue ri = bsts_integer_from_words_copy(1, right.len, right.words);
    BValue p = bsts_integer_from_uint64(prod);

    BValue v1 = bsts_integer_negate(bsts_integer_times(p, ri));
    BValue result = bsts_integer_add(li, v1);
    return result;
}

BSTS_Int_Div_Mod bsts_integer_search_div_mod(BSTS_Int_Operand left, BSTS_Int_Operand right, uint64_t low, uint64_t high) {
    while (1) {
      uint64_t mid = (high >> 1) + (low >> 1);
      if ((high & low) & 1) {
        // both lowest bits are 0
        mid = mid + 1;
      }
      BValue mod = bsts_integer_diff_prod(left, mid, right);
      //println(s"with l = $l, r = $r search($low, $high) gives mid = $mid, c = $c")
      if (bsts_integer_lt_zero(mod)) {
        // mid is too big
        high = mid;
      }
      else {
        BSTS_Int_Operand mod_op;
        uint32_t mod_buffer[2];
        bsts_integer_load_op(mod, mod_buffer, &mod_op);
        int cmp_mod_r = compare_abs(mod_op.len, mod_op.words, right.len, right.words);
        if (cmp_mod_r >= 0) {
          // mid is too small
          low = mid;
        }
        else {
          // 0 < mod < r
          // the div result fits in 2 words
          BValue div = bsts_integer_from_uint64(mid);
          BSTS_Int_Div_Mod result = { div, mod };
          return result;
        }
      }
    }

    // this is unreachable
    BSTS_Int_Div_Mod result = { 0, 0 };
    return result;
}

// (&Integer, &Integer) -> (Integer, Integer)
// required invariants: 1 < r_op < l_op < (r_op << 32)
BSTS_Int_Div_Mod bsts_integer_divmod_top(BSTS_Int_Operand l_op, BSTS_Int_Operand r_op) {
    // we keep the top most word of n and divide
    // since we know that r > 0, r_op.len > 0
    uint64_t right_top = (uint64_t)r_op.words[r_op.len - 1];
    uint64_t llow = (uint64_t)(l_op.words[r_op.len - 1]); 
    uint64_t lhigh = (uint64_t)((l_op.len > r_op.len) ? l_op.words[r_op.len] : 0);
    uint64_t left_top = (lhigh << 32) | llow;
    // this division can be done with unsigned longs
    uint64_t div_guess = left_top / right_top;
    BValue mod = bsts_integer_diff_prod(l_op, div_guess, r_op);
    if (bsts_integer_lt_zero(mod)) {
      // divGuess is too big, we know right_top + 1 can't overflow
      return bsts_integer_search_div_mod(l_op, r_op, left_top / (right_top + 1), div_guess);
    }
    else {
      BSTS_Int_Operand mod_op;
      uint32_t mod_buffer[2];
      bsts_integer_load_op(mod, mod_buffer, &mod_op);
      int cmp_mod_r = compare_abs(mod_op.len, mod_op.words, r_op.len, r_op.words);
      if (cmp_mod_r > 0) {
        // divGuess is too small
        uint64_t upper;
        if (left_top < UINT64_MAX) {
          upper = (left_top + 1) / right_top;
        }
        else {
          // left_top + 1 will overflow, so instead we do
          // (left_top >> 1) + 1 / (right_top >> 1)
          // we know that right_top > 1, so the denominator is never zero
          upper = ((left_top >> 1) + 1) / (right_top >> 1);
        }
        return bsts_integer_search_div_mod(l_op, r_op, div_guess, upper);
      }
      else {
        // it's good
        BValue div = bsts_integer_from_uint64(div_guess);
        BSTS_Int_Div_Mod result = { div, mod };
        return result;
      }
    }
}

// (&Integer, &Integer) -> (Integer, Integer)
BSTS_Int_Div_Mod bsts_integer_divmod_pos(BSTS_Int_Operand l_op, BSTS_Int_Operand r_op) {
  // this is shift right compare
  int cmp_l1_r = compare_abs(l_op.len - 1, l_op.words + 1, r_op.len, r_op.words);
  if (cmp_l1_r >= 0) {
    // we can use the recursive algo:
    BSTS_Int_Operand l1 = { l_op.len - 1, l_op.sign, l_op.words + 1 };
    BSTS_Int_Div_Mod div_mod_1 = bsts_integer_divmod_pos(l1, r_op);
    // we know that d1 >= 1, because l1 >= r
    // l = l1 * b + l0
    // l1 = d1 * r + m1
    // l = (d1 * r + m1) * b + l0
    // l = d1 * r * b + (m1 * b + l0)
    // l0 is the low 32 bits of l
    // we know that m1 * b + l0 < l
    BValue d1 = div_mod_1.div;
    BValue m1 = div_mod_1.mod;
    // this must be a big integer if it isn't zero
    BValue m1_shift = bsts_integer_shift_left(m1, bsts_integer_from_int(32));
    // next_left = (m1 << 32) | l0
    uint32_t next_left_temp[2];
    BSTS_Int_Operand next_left_operand;
    bsts_integer_load_op(m1_shift, next_left_temp, &next_left_operand);
    // we own m1_shift so we can modify the words
    next_left_operand.words[0] = l_op.words[0];

    BSTS_Int_Div_Mod div_mod_next = bsts_integer_divmod_pos(next_left_operand, r_op);
    // we are done
    // m1 * b + l0 == md1 * r + mm1
    // l = d1 * r * b + md1 * r + mm1 = (d1 * b + md1) * r + mm1
    // TODO this is next_div += (d1 << 32), and we own d1 and next_div
    // to we could reuse the memory if we are careful
    BValue div_shift = bsts_integer_shift_left(d1, bsts_integer_from_int(32));
    BValue div = bsts_integer_add(div_shift, div_mod_next.div);
    // we are done with div_shift and div_mod_next.div now
    div_mod_next.div = div;
    // but we don't need to do this
    // div_mod_next.mod = div_mod_next.mod;
    return div_mod_next;
  }
  else {
    int cmp_l_r = compare_abs(l_op.len, l_op.words, r_op.len, r_op.words);
    if (cmp_l_r > 0) {
      // l > r but l < (r << 32)
      return bsts_integer_divmod_top(l_op, r_op);
    }
    else if (cmp_l_r < 0) {
      // l < r
      BSTS_Int_Div_Mod res = {
        bsts_integer_from_int(0),
        bsts_integer_from_words_copy(!l_op.sign, l_op.len, l_op.words)
      };
      return res;
    }
    else {
      // l == n
      BSTS_Int_Div_Mod res = { bsts_integer_from_int(1), bsts_integer_from_int(0) };
      return res;
    }
  }
}

_Bool bsts_integer_is_zero(BValue v) {
  return bsts_integer_cmp_zero(v) == 0;
}

int bsts_integer_cmp_zero_slow(BValue v) {
  if (IS_SMALL(v)) {
    int64_t small = GET_SMALL_INT(v);
    return (small > 0) - (small < 0);
  }

  // Canonical integers never heap-allocate zero or any small-magnitude value.
  BSTS_Integer* integer = GET_BIG_INT(v);
  return integer->sign ? -1 : 1;
}

static _Bool bsts_integer_abs_power_of_two_shift(BValue value, uint64_t* shift_bits_out) {
  if (IS_SMALL(value)) {
    uint64_t magnitude = bsts_abs_i64(GET_SMALL_INT(value));
    if ((magnitude == 0U) || ((magnitude & (magnitude - UINT64_C(1))) != 0U)) {
      return 0;
    }
    *shift_bits_out = (uint64_t)bsts_u64_ctz_nonzero(magnitude);
    return 1;
  }

  BSTS_Integer* integer = GET_BIG_INT(value);
  size_t found_index = 0U;
  uint32_t found_word = 0U;
  for (size_t i = 0; i < integer->len; i++) {
    uint32_t word = integer->words[i];
    if (word == 0U) continue;
    if (found_word != 0U) {
      return 0;
    }
    found_word = word;
    found_index = i;
  }

  if ((found_word == 0U) || ((found_word & (found_word - 1U)) != 0U)) {
    return 0;
  }

  *shift_bits_out = (uint64_t)(found_index * 32U + bsts_u32_ctz_nonzero(found_word));
  return 1;
}

static BValue bsts_integer_div_mod_power_of_two(BValue l, BValue r, uint64_t shift_bits) {
  _Bool left_neg = bsts_integer_lt_zero(l);
  _Bool right_neg = bsts_integer_lt_zero(r);
  BValue left_abs = left_neg ? bsts_integer_negate(l) : l;
  BValue right_abs = right_neg ? bsts_integer_negate(r) : r;
  BValue shift = bsts_integer_from_uint64(shift_bits);
  BValue div = bsts_integer_shift_left(left_abs, bsts_integer_negate(shift));
  BValue mod = bsts_integer_and(left_abs, bsts_integer_dec(right_abs));

  if (!bsts_integer_is_zero(mod)) {
    if (!left_neg) {
      if (right_neg) {
        div = bsts_integer_negate(bsts_integer_inc(div));
        mod = bsts_integer_sub(mod, right_abs);
      }
    } else {
      if (!right_neg) {
        div = bsts_integer_negate(bsts_integer_inc(div));
        mod = bsts_integer_sub(right_abs, mod);
      } else {
        mod = bsts_integer_negate(mod);
      }
    }
  } else if (right_neg ^ left_neg) {
    div = bsts_integer_negate(div);
  }

  return alloc_struct2(div, mod);
}

// (&Integer, &Integer) -> (Integer, Integer)
// div_mod(l, r) == (d, m) <=> l = r * d + m
BValue bsts_integer_div_mod(BValue l, BValue r) {
    _Bool r_is_small = IS_SMALL(r);
    if (r_is_small) {
      int64_t rs = GET_SMALL_INT(r);
      if (rs == 0) {
        // we define division by zero as (0, l)
        return alloc_struct2(bsts_integer_from_int(0), l);
      }
      if (rs == 1) {
        return alloc_struct2(l, bsts_integer_from_int(0));
      }
      if (rs == -1) {
        return alloc_struct2(
          bsts_integer_negate(l),
          bsts_integer_from_int(0));
      }
      if (IS_SMALL(l)) {
        // normal integer division works
        int64_t ls = GET_SMALL_INT(l);
        // C rounds to 0, but bosatsu and python round to -inf
        int64_t div = ls / rs;
        int64_t mod = ls % rs;
        _Bool lpos = ls >= 0;
        _Bool rpos = rs >= 0;
        if ((mod != 0) & (lpos ^ rpos)) {
          // need to repair, mod != 0 & at least one is negative
          // div * r + mod == l, but we may need to shift r towards zero
          // when we shift div = (div - 1) so mod = mod + r
          div = div - 1;
          mod = mod + rs;
        }
        return alloc_struct2(bsts_integer_from_int64(div), bsts_integer_from_int64(mod));
      }
    }
    if (bsts_integer_is_zero(r)) {
        // we define division by zero as (0, l)
        return alloc_struct2(bsts_integer_from_int(0), l);
    }
    if ((!IS_SMALL(l) || !r_is_small)) {
      uint64_t shift_bits = 0U;
      if (bsts_integer_abs_power_of_two_shift(r, &shift_bits)) {
        return bsts_integer_div_mod_power_of_two(l, r, shift_bits);
      }
    }

    // the general case is below
    uint32_t left_temp[2];
    uint32_t right_temp[2];
    BSTS_Int_Operand left_operand;
    BSTS_Int_Operand right_operand;

    // Prepare left operand
    bsts_integer_load_op(l, left_temp, &left_operand);
    // keep positive
    _Bool left_neg = left_operand.sign;
    left_operand.sign = 0;
    // Prepare right operand
    bsts_integer_load_op(r, right_temp, &right_operand);
    // keep positive
    _Bool right_neg = right_operand.sign;
    right_operand.sign = 0;
    BSTS_Int_Div_Mod divmod = bsts_integer_divmod_pos(left_operand, right_operand);
    // now we need to 
    BValue div = divmod.div;
    BValue mod = divmod.mod;
    if (!bsts_integer_is_zero(mod)) {
      if (!left_neg) {
        if (!right_neg) {
          // l = d r + m
        }
        else {
          // l = dr + m
          // l = (-d)(-r) + m - r + r
          // l = -(d + 1) (-r) + (m + (-r))
          BValue div1 = bsts_integer_negate(bsts_integer_inc(div));
          div = div1;
          BValue mod1 = bsts_integer_add(mod, r);
          mod = mod1;
        }
      }
      else {
        if (!right_neg) {
          // -l = (-d - 1) r + (r - m)
          BValue div1 = bsts_integer_negate(bsts_integer_inc(div));
          div = div1;
          BValue neg_mod = bsts_integer_negate(mod);
          BValue mod1 = bsts_integer_add(r, neg_mod);
          mod = mod1;
        }
        else {
          //  l = d * r + m
          // -l = d (-r) + -m
          mod = bsts_integer_negate(mod);
        }
      }
    }
    else {
      // mod == 0
      if (right_neg ^ left_neg) {
        div = bsts_integer_negate(div);
      }
    }
    return alloc_struct2(div, mod);
}

// Floor division of two small Ints, the common case of bsts_integer_div_mod,
// without allocating its result pair. Returns 0 if either is not small or
// the divisor is zero.
static inline _Bool bsts_small_div_mod(BValue l, BValue r, int64_t* div_out, int64_t* mod_out) {
    if (!(IS_SMALL(l) && IS_SMALL(r))) return 0;
    int64_t rs = GET_SMALL_INT(r);
    if (rs == 0) return 0;
    int64_t ls = GET_SMALL_INT(l);
    // Small Ints have 63 bits, so ls / rs cannot overflow, even for rs == -1.
    // C rounds to 0, but bosatsu and python round to -inf
    int64_t div = ls / rs;
    int64_t mod = ls % rs;
    if ((mod != 0) & ((ls >= 0) ^ (rs >= 0))) {
      div = div - 1;
      mod = mod + rs;
    }
    *div_out = div;
    *mod_out = mod;
    return 1;
}

BValue bsts_integer_div(BValue l, BValue r) {
    int64_t div;
    int64_t mod;
    if (bsts_small_div_mod(l, r, &div, &mod)) {
      return bsts_integer_from_int64(div);
    }
    return get_struct_index(bsts_integer_div_mod(l, r), 0);
}

BValue bsts_integer_mod(BValue l, BValue r) {
    int64_t div;
    int64_t mod;
    if (bsts_small_div_mod(l, r, &div, &mod)) {
      // |mod| < |r|, so it is small
      return bsts_small_int_from_int64_unchecked(mod);
    }
    return get_struct_index(bsts_integer_div_mod(l, r), 1);
}

void free_statics(void) {
  BSTS_OBJ* rc;
  do {
    rc = pop();
    if (rc == NULL) return;
  } while(1);
}

/**
 * The first read of a top level value: see bsts_read_or_build in bosatsu_runtime.h.
 * This may build twice in concurrency situations but recall Bosatsu is a statically typed
 * and pure language, so running a constructor twice is never a problem, it just creates
 * some extra garbage to collect.
 */
BValue bsts_read_or_build_slow(_Atomic BValue* target, BConstruct cons) {
    BValue result = cons();
    BValue expected = BSTS_TOP_LEVEL_UNINIT;
    if (atomic_compare_exchange_strong(target, &expected, result)) {
        free_on_close(result);
        return result;
    }
    // Another thread stored its value first: every reader uses that one.
    return expected;
}

/*
typedef struct BSTS_Test_Result {
  char* package_name;
  int passes;
  int fails;
  uint64_t elapsed_nanos;
} BSTS_Test_Result;

enum Test:
  Assertion(value: Bool, message: String)
  TestSuite(name: String, tests: List[Test])

  test_value() returns a Test
*/
typedef struct BSTS_PassFail {
  int passes;
  int fails;
} BSTS_PassFail;

static uint64_t bsts_monotonic_nanos(void) {
#if defined(CLOCK_MONOTONIC)
  struct timespec ts;
  if (clock_gettime(CLOCK_MONOTONIC, &ts) != 0) {
    return UINT64_C(0);
  }
  if (ts.tv_sec < 0 || ts.tv_nsec < 0) {
    return UINT64_C(0);
  }
  return ((uint64_t)ts.tv_sec * UINT64_C(1000000000)) + (uint64_t)ts.tv_nsec;
#else
  return UINT64_C(0);
#endif
}

static uint64_t bsts_elapsed_nanos_since(uint64_t start_nanos) {
  uint64_t end_nanos = bsts_monotonic_nanos();
  if (start_nanos == UINT64_C(0) || end_nanos == UINT64_C(0) || end_nanos < start_nanos) {
    return UINT64_C(0);
  }
  return end_nanos - start_nanos;
}

static double bsts_nanos_to_seconds(uint64_t elapsed_nanos) {
  return (double)elapsed_nanos / 1000000000.0;
}

void print_indent(int indent) {
  for(int z = 0; z < indent; z++) {
    printf(" ");
  }
}

static void bsts_print_test_summary(int indent, int passes, int fails) {
  print_indent(indent);
  if (fails == 0) {
    printf("passed: \033[32m%i\033[0m\n", passes);
  }
  else {
    printf("passed: \033[32m%i\033[0m, failed: \033[31m%i\033[0m\n", passes, fails);
  }
}

_Bool bsts_test_argv_has_quiet(int argc, char** argv) {
  for (int i = 1; i < argc; i++) {
    if (strcmp(argv[i], "--quiet") == 0) {
      return 1;
    }
  }
  return 0;
}

BSTS_PassFail bsts_check_test(BValue v, int indent) {
  int passes = 0;
  int fails = 0;
  if (get_variant(v) == 0) {
    _Bool success = bsts_bool_value(get_enum_index(v, 0));
    if (!success) {
      BValue message = get_enum_index(v, 1);
      print_indent(indent);
      // red failure
      printf("\033[31mfailure: ");
      bsts_string_println(message);
      printf("\033[0m");
      ++fails;
    }
    else {
      ++passes;
    }
  }
  else {
    // must be the (Suite, List[Test])
    BValue suite_name = get_enum_index(v, 0);
    BValue suite_tests = get_enum_index(v, 1);
    print_indent(indent);
    bsts_string_print(suite_name);
    printf(":\n");
    // loop through all the children
    int next_indent = indent + 4;
    int this_fails = 0;
    int this_passes = 0;
    while(!bsts_list_is_empty(suite_tests)) {
      BValue t1 = bsts_list_head(suite_tests);
      suite_tests = bsts_list_tail(suite_tests);
      BSTS_PassFail tests = bsts_check_test(t1, next_indent);
      this_passes += tests.passes;
      this_fails += tests.fails;
    }
    bsts_print_test_summary(next_indent, this_passes, this_fails);
    passes += this_passes;
    fails += this_fails;
  }

  BSTS_PassFail res = { passes, fails };
  return res;
}

static BSTS_PassFail bsts_count_test(BValue v) {
  int passes = 0;
  int fails = 0;
  if (get_variant(v) == 0) {
    _Bool success = bsts_bool_value(get_enum_index(v, 0));
    if (success) {
      ++passes;
    }
    else {
      ++fails;
    }
  }
  else {
    BValue suite_tests = get_enum_index(v, 1);
    while(!bsts_list_is_empty(suite_tests)) {
      BValue t1 = bsts_list_head(suite_tests);
      suite_tests = bsts_list_tail(suite_tests);
      BSTS_PassFail tests = bsts_count_test(t1);
      passes += tests.passes;
      fails += tests.fails;
    }
  }

  BSTS_PassFail res = { passes, fails };
  return res;
}

static void bsts_print_test_failures(BValue v, int indent) {
  if (get_variant(v) == 0) {
    _Bool success = bsts_bool_value(get_enum_index(v, 0));
    if (!success) {
      BValue message = get_enum_index(v, 1);
      print_indent(indent);
      printf("\033[31mfailure: ");
      bsts_string_println(message);
      printf("\033[0m");
    }
    return;
  }

  BValue suite_name = get_enum_index(v, 0);
  BValue suite_tests = get_enum_index(v, 1);
  _Bool wrote_header = 0;
  int next_indent = indent + 4;
  while(!bsts_list_is_empty(suite_tests)) {
    BValue t1 = bsts_list_head(suite_tests);
    suite_tests = bsts_list_tail(suite_tests);
    BSTS_PassFail tests = bsts_count_test(t1);
    if (tests.fails > 0) {
      if (!wrote_header) {
        print_indent(indent);
        bsts_string_print(suite_name);
        printf(":\n");
        wrote_header = 1;
      }
      bsts_print_test_failures(t1, next_indent);
    }
  }
}

static BSTS_Test_Result bsts_test_run_value(
    char* package_name,
    BValue res,
    _Bool quiet,
    uint64_t elapsed_nanos
) {
  printf("%s: %.3fs\n", package_name, bsts_nanos_to_seconds(elapsed_nanos));

  BSTS_PassFail this_test;
  if (quiet) {
    this_test = bsts_count_test(res);
    if (this_test.fails > 0) {
      bsts_print_test_failures(res, 4);
    }
  }
  else {
    this_test = bsts_check_test(res, 4);
    if (get_variant(res) == 0) {
      bsts_print_test_summary(4, this_test.passes, this_test.fails);
    }
  }

  BSTS_Test_Result test_res = {
    package_name,
    this_test.passes,
    this_test.fails,
    elapsed_nanos
  };
  return test_res;
}

BSTS_Test_Result bsts_test_run(
    char* package_name,
    BConstruct test_value,
    _Bool quiet
) {
  uint64_t start_nanos = bsts_monotonic_nanos();
  BValue res = test_value();
  uint64_t elapsed_nanos = bsts_elapsed_nanos_since(start_nanos);
  return bsts_test_run_value(package_name, res, quiet, elapsed_nanos);
}

BSTS_Test_Result bsts_test_run_prog(
    char* package_name,
    BConstruct test_value,
    _Bool quiet
) {
  uint64_t start_nanos = bsts_monotonic_nanos();
  BSTS_Prog_Test_Result prog_result = bsts_Bosatsu_Prog_run_test(test_value());
  uint64_t elapsed_nanos = bsts_elapsed_nanos_since(start_nanos);
  if (prog_result.is_error) {
    BSTS_PassFail failed = { 0, 1 };
    printf("%s: %.3fs\n", package_name, bsts_nanos_to_seconds(elapsed_nanos));
    print_indent(4);
    printf("\033[31mfailure: ProgTest raised an uncaught error\033[0m\n");
    if (!quiet) {
      bsts_print_test_summary(4, failed.passes, failed.fails);
    }

    BSTS_Test_Result test_res = {
      package_name,
      failed.passes,
      failed.fails,
      elapsed_nanos
    };
    return test_res;
  }

  return bsts_test_run_value(
      package_name,
      prog_result.value,
      quiet,
      elapsed_nanos
  );
}

int bsts_test_result_print_summary(int count, BSTS_Test_Result* results) {
  int total_fails = 0;
  int total_passes = 0;
  uint64_t total_elapsed_nanos = UINT64_C(0);
  for (int i = 0; i < count; i++) {
    total_fails += results[i].fails;
    total_passes += results[i].passes;
    if (UINT64_MAX - total_elapsed_nanos < results[i].elapsed_nanos) {
      total_elapsed_nanos = UINT64_MAX;
    } else {
      total_elapsed_nanos += results[i].elapsed_nanos;
    }
  }

  if (total_fails > 0) {
    printf("\n\npackages with failures:\n");
    for (int i = 0; i < count; i++) {
      if (results[i].fails > 0) {
        printf("\t%s\n", results[i].package_name);
      }
    }
    printf("\n");
  }

  const char* fail_color = total_fails > 0 ? "\033[31m" : "";
  const char* fail_reset = total_fails > 0 ? "\033[0m" : "";
  int total_tests = total_passes + total_fails;
  const char* test_word = (total_tests == 1) ? "test" : "tests";
  printf(
      "\n%i %s, \033[32m%i passed\033[0m %s%i failed%s in %.3fs\n",
      total_tests,
      test_word,
      total_passes,
      fail_color,
      total_fails,
      fail_reset,
      bsts_nanos_to_seconds(total_elapsed_nanos)
  );
  return (total_fails > 0);
}
