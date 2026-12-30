// A C external built with the installed static library. Keep this the
// only Bosatsu include. Generated C can use every layout after inlining
// all calls to the package that supplies its operations.
#include "bosatsu_runtime.h"

#undef NDEBUG
#include <assert.h>
#include <gc.h>
#include <string.h>

_Static_assert(BSTS_RUNTIME_ABI == 3, "Review the public layouts for this ABI");
_Static_assert(offsetof(BSTS_Array, data) == 0 && offsetof(BSTS_Array, len) == 8, "Array layout");
_Static_assert(offsetof(BSTS_Bytes, data) == 0 && offsetof(BSTS_Bytes, len) == 8, "Bytes layout");
_Static_assert(offsetof(BSTS_String, bytes) == 0 && offsetof(BSTS_String, len) == 8, "String layout");
_Static_assert(offsetof(BSTS_Integer, len) == 0 && offsetof(BSTS_Integer, sign) == 8 &&
               offsetof(BSTS_Integer, words) == 12, "large Int layout");
_Static_assert(offsetof(BSTS_Enum, tag) == 0 && offsetof(BSTS_Enum, fields) == 8,
               "tagged enum layout");
_Static_assert(offsetof(BSTS_Closure, fn) == 0 && offsetof(BSTS_Closure, slot_len) == 8 &&
               offsetof(BSTS_Closure, slots) == 16, "closure layout");

static BValue plus_one(BValue x) {
  return x + 1;
}

static BValue add_captures(BValue* slots, BValue x) {
  return x + slots[0] + slots[1];
}

static BValue saved_function(void) {
  static const BSTS_Closure plus = BSTS_STATIC_FN_INIT(1, plus_one);
  return alloc_struct2(BSTS_VALUE_FROM_PTR(&plus), 4);
}

static void check_functions(void) {
  BValue pair = saved_function();
  GC_gcollect();
  BValue pure = get_struct_index(pair, 0);
  assert(pure == get_struct_index(saved_function(), 0));
  assert(BSTS_CONST_PTR(BSTS_Closure, pure)->slot_len == 0);
  assert(call_fn1(pure, get_struct_index(pair, 1)) == 5);
  const BSTS_Call step = bsts_prepare_call(pure);
  assert(step.slots == NULL && call_prepared1(step, 8) == 9);

  BValue boxed = alloc_boxed_pure_fn1(plus_one);
  assert(BSTS_CONST_PTR(BSTS_Closure, boxed)->slot_len == 0);
  assert(call_fn1(boxed, 5) == 6);

  BValue* slots = alloc_closure1_slots(2, add_captures);
  slots[0] = 3;
  slots[1] = 7;
  BValue fn = bsts_closure_from_slots(slots);
  const BSTS_Closure* closure = BSTS_CONST_PTR(BSTS_Closure, fn);
  assert(closure->slot_len == 2 && closure->slots == slots);
  assert(call_fn1(fn, 2) == 12);

  BSTS_Closure* fresh = BSTS_NEW_CLOSURE(1, 2, add_captures);
  fresh->slots[0] = 4;
  fresh->slots[1] = 5;
  const BSTS_Call add = bsts_prepare_call(BSTS_VALUE_FROM_PTR(fresh));
  assert(add.slots == fresh->slots);
  GC_gcollect();
  assert(call_prepared1(add, 3) == 12);
  assert(call_prepared1(add, 4) == 13);
}

static void* finalized;

static void record_payload(void* payload) {
  finalized = payload;
}

static void check_finalizer(void) {
  static int payload;
  BValue value = alloc_external(&payload, record_payload);
  assert(get_external(value) == &payload);
  // Take the callback back from the collector and run it synchronously.
  // No assumption about when the collector finds an unreachable object.
  GC_finalization_proc fn = NULL;
  void* data = NULL;
  void* wrapper = bsts_bvalue_to_ptr(value);
  GC_register_finalizer(wrapper, NULL, NULL, &fn, &data);
  assert(fn != NULL);
  fn(wrapper, data);
  assert(finalized == &payload);
}

static void check_integers(void) {
  uint32_t scratch[2];
  BSTS_Integer_View zero = bsts_integer_view(bsts_integer_from_int(0), scratch);
  assert(!zero.negative && zero.len == 1 && zero.words[0] == 0);

  BValue small = bsts_integer_from_int64(BSTS_SMALL_INT_MIN);
  BSTS_Integer_View v = bsts_integer_view(small, scratch);
  assert(v.negative && v.len == 2 && v.words == scratch);
  assert(v.words[0] == 0 && v.words[1] == UINT32_C(0x40000000));

  const uint32_t words[] = {7, 0, 3, 0};
  for (int negative = 0; negative <= 1; negative++) {
    BValue n = bsts_integer_from_words_copy(!negative, 4, words);
    assert(!bsts_integer_is_small(n));
    const BSTS_Integer* heap = BSTS_CONST_PTR(BSTS_Integer, n);
    v = bsts_integer_view(n, scratch);
    assert(v.words == heap->words && v.len == 3 && v.negative == negative);
    assert(memcmp(v.words, words, 3 * sizeof(uint32_t)) == 0);
    assert(bsts_integer_equals(n, bsts_integer_from_words_copy(!v.negative, v.len, v.words)));
  }
}

static void check_strings(void) {
  const char text[] = "\xc3\xa9";
  BValue tiny = bsts_string_from_utf8_bytes_copy(2, text);
  char* out;
  BValue heap = bsts_string_alloc(2, &out);
  memcpy(out, text, 2);
  assert(bsts_is_immediate(tiny) && !bsts_is_immediate(heap));
  assert(bsts_string_equals(tiny, heap));
  assert(BSTS_CONST_PTR(BSTS_String, heap)->len == 2);
  assert(bsts_string_substring(tiny, 0, 1) == 0);
  assert(bsts_string_substring(heap, 1, 1) == 0);
  assert(bsts_string_substring_tail(heap, 1) == 0);
  assert(bsts_string_equals(bsts_string_substring(heap, 0, 2), tiny));

  BSTS_String_View utf8 = bsts_string_view_ref(&heap);
  BValue bytes = bsts_bytes_wrap((const uint8_t*)utf8.bytes, utf8.len);
  BSTS_Bytes view = bsts_bytes_view(&bytes);
  assert(bsts_is_immediate(bytes) && view.len == 2 && memcmp(view.data, text, 2) == 0);
}

static BValue slices(void) {
  BValue* items = bsts_array_alloc_data("test_external", 10);
  uint8_t* data = bsts_bytes_alloc_data(10);
  for (int i = 0; i < 10; i++) {
    items[i] = bsts_float64_from_double(i + 0.5);
    data[i] = (uint8_t)i;
  }
  BValue array = bsts_array_wrap(items + 1, 8);
  BValue bytes = bsts_bytes_wrap(data + 1, 8);
  assert(BSTS_CONST_PTR(BSTS_Array, array)->data == items + 1);
  assert(bsts_bytes_view(&bytes).data == data + 1);
  return alloc_struct2(array, bytes);
}

int main(void) {
  BSTS_GC_INIT();
  check_finalizer();
  check_functions();
  check_integers();
  check_strings();

  BValue empty = bsts_array_wrap(bsts_array_alloc_data("test_external", 0), 0);
  assert(BSTS_CONST_PTR(BSTS_Array, empty)->len == 0);
  assert(BSTS_CONST_PTR(BSTS_Array, empty)->data == NULL);
  BValue pair = slices();
  GC_gcollect();
  const BSTS_Array* array = BSTS_CONST_PTR(BSTS_Array, get_struct_index(pair, 0));
  BValue bytes = get_struct_index(pair, 1);
  BSTS_Bytes view = bsts_bytes_view(&bytes);
  assert(array->len == 8 && view.len == 8);
  assert(bsts_index_in_range(7, array->len) && !bsts_index_in_range(-1, array->len));
  assert(!bsts_index_in_range(INT64_MAX, array->len));
  assert(bsts_width_in_range(0, view.len, 8) && !bsts_width_in_range(1, view.len, 8));
  assert(!bsts_width_in_range(INT64_MAX, view.len, 4));
  assert(bsts_width_in_range(6, view.len, 2) && !bsts_width_in_range(7, view.len, 2));
  assert(bsts_load_le16(view.data + 6) == UINT16_C(0x0807));
  assert(bsts_load_be16(view.data + 6) == UINT16_C(0x0708));
  assert(bsts_load_le32(view.data) == UINT32_C(0x04030201));
  assert(bsts_load_be32(view.data) == UINT32_C(0x01020304));
  assert(bsts_load_le64(view.data) == UINT64_C(0x0807060504030201));
  assert(bsts_load_be64(view.data) == UINT64_C(0x0102030405060708));
  for (size_t i = 0; i < view.len; i++) {
    assert(view.data[i] == i + 1);
    assert(bsts_float64_to_double(array->data[i]) == i + 1.5);
  }

  BValue one = bsts_int64_from_int64(1);
  assert(one == 1 && alloc_struct1(one) == one && one == bsts_option_none());
  assert(bsts_int64_from_int64(INT64_MIN) == UINT64_C(0x8000000000000000));
  assert(bsts_float64_from_double(-0.0) == UINT64_C(0x8000000000000000));
  BValue some = bsts_option_some(one);
  assert(bsts_option_is_some(some) && bsts_int64_to_int64(bsts_option_get(some)) == 1);
  BValue nested = bsts_option_some(bsts_option_none());
  assert(bsts_option_is_some(nested) && !bsts_option_is_some(bsts_option_get(nested)));
  const BValue* fields = bsts_struct_fields(pair);
  assert(fields[0] == get_struct_index(pair, 0) && fields[1] == bytes);
  BValue tagless = alloc_tagless2(some, pair);
  assert(get_tagless_index(tagless, 0) == some && get_tagless_index(tagless, 1) == pair);
  BValue tagged = alloc_enum2(3, some, pair);
  const BSTS_Enum* variant = BSTS_CONST_PTR(BSTS_Enum, tagged);
  assert(variant->tag == 3 && variant->fields[0] == some && variant->fields[1] == pair);
  assert(get_variant(tagged) == 3 && get_enum_index(tagged, 1) == pair);
  assert(get_variant(alloc_enum0(2)) == 2);
  assert(bsts_tag_of(bsts_tag_value(2)) == 2);
  return 0;
}
