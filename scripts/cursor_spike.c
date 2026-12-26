// Compile with the directory containing the generated probe.c on the include path.
#include "probe.c"
#include <assert.h>
#include <stdio.h>
#include <time.h>

#define GENERATED(name) bsts_glob_CursorProbe_l_##name
typedef BValue (*Probe)(BValue);

static BValue hand_prefix(BValue s) {
    BSTS_String_View v = bsts_string_view_ref(&s);
    return v.len >= 7 && !memcmp(v.bytes, "http://", 7);
}

static BValue hand_suffix(BValue s) {
    BSTS_String_View v = bsts_string_view_ref(&s);
    return v.len && v.bytes[v.len - 1] == '!';
}

static BValue hand_segment(BValue s) {
    BSTS_String_View v = bsts_string_view_ref(&s);
    return v.len >= 3 && v.bytes[0] == 'p' && v.bytes[v.len - 1] == 'b'
        && memchr(v.bytes + 1, 'a', v.len - 2) != NULL;
}

static BValue hand_list(BValue xs) {
    if (bsts_list_is_empty(xs) || bsts_list_head(xs) != bsts_char_from_code_point('p')) return 0;
    xs = bsts_list_tail(xs);
    int found = 0;
    while (!bsts_list_is_empty(xs)) {
        BValue c = bsts_list_head(xs);
        xs = bsts_list_tail(xs);
        if (bsts_list_is_empty(xs)) return found && c == bsts_char_from_code_point('b');
        found |= c == bsts_char_from_code_point('a');
    }
    return 0;
}

static BValue hand_split(BValue s) {
    BSTS_String_View v = bsts_string_view_ref(&s);
    const char *eq = v.len ? memchr(v.bytes, '=', v.len) : NULL;
    if (!eq) {
        BValue empty = bsts_string_from_utf8_bytes_static(0, NULL);
        return alloc_struct2(empty, empty);
    }
    size_t i = eq - v.bytes;
    return alloc_struct2(bsts_string_substring(s, 0, i),
                         bsts_string_substring(s, i + 1, v.len));
}

static void check_outputs(void) {
    BValue s = bsts_string_from_utf8_bytes_static(6, "a👋b");
    BValue x = bsts_cursor_position(7), y = bsts_cursor_position(8);
    assert(bsts_cursor_position(0) == bsts_integer_from_int(0));
    assert(bsts_cursor_index(bsts_cursor_position(BSTS_STRING_MAX_LEN)) == BSTS_STRING_MAX_LEN);
    assert(bsts_cursor_position(BSTS_STRING_MAX_LEN) > bsts_cursor_position(BSTS_STRING_MAX_LEN - 1));
    assert(!bsts_cursor_find(BSTS_CURSOR_PREFIX, s, 0, SIZE_MAX, "b", 1, &x, &y));
    assert(!bsts_cursor_find(BSTS_CURSOR_SUFFIX, s, 1, SIZE_MAX, "a👋b", 6, &x, &y));
    assert(!bsts_cursor_find(BSTS_CURSOR_ANYWHERE, s, 1, 5, "b", 1, &x, &y));
    assert(!bsts_cursor_next(s, 6, 0, &x, &y));
    assert(!bsts_cursor_next(s, 1, 1, &x, &y)); // one more character follows
    assert(bsts_cursor_index(x) == 7 && bsts_cursor_index(y) == 8);
    assert(bsts_cursor_find(BSTS_CURSOR_PREFIX, s, 1, 5, "👋", 4, &x, &y));
    assert(bsts_cursor_index(x) == 1 && bsts_cursor_index(y) == 5);
    assert(bsts_cursor_find(BSTS_CURSOR_SUFFIX, s, 0, 5, "👋", 4, &x, &y));
    assert(bsts_cursor_index(x) == 1 && bsts_cursor_index(y) == 5);
    assert(bsts_cursor_find(BSTS_CURSOR_ANYWHERE, s, 1, 5, "👋", 4, &x, &y));
    assert(bsts_cursor_index(x) == 1 && bsts_cursor_index(y) == 5);
    assert(bsts_cursor_next(s, bsts_cursor_index(x), 0, &y, &x));
    assert(y == bsts_char_from_code_point(0x1f44b) && bsts_cursor_index(x) == 5);
    assert(bsts_cursor_next(s, bsts_cursor_index(x), 1, &y, &x));
    assert(y == bsts_char_from_code_point('b') && bsts_cursor_index(x) == 6);
    assert(bsts_cursor_find(BSTS_CURSOR_ANYWHERE, s, 6, 6, "", 0, &x, &y));
    assert(bsts_cursor_index(x) == 6 && x == y);
    assert(bsts_cursor_find(BSTS_CURSOR_SUFFIX, s, 0, 5, "", 0, &x, &y));
    assert(bsts_cursor_index(x) == 5 && x == y);
    assert(!bsts_cursor_find(BSTS_CURSOR_ANYWHERE, s, 6, 5, "", 0, &x, &y));
}

static void check(const char *data, size_t n) {
    BValue s = bsts_string_from_utf8_bytes_copy(n, data);
    BValue ht = GENERATED(headtail)(s);
    assert(get_struct_index(ht, 0) == (n ? bsts_string_char_at(s, 0) : bsts_char_from_code_point('?')));
    assert(bsts_string_equals(get_struct_index(ht, 1),
        bsts_string_substring_tail(s, n ? bsts_string_code_point_bytes(s, 0) : 0)));
    assert(GENERATED(one)(s) == (n == 4 && !memcmp(data, "👋", 4)));
    assert(GENERATED(prefix)(s) == hand_prefix(s));
    assert(GENERATED(suffix)(s) == hand_suffix(s));
    assert(GENERATED(segment)(s) == hand_segment(s));
    assert(GENERATED(overlap)(s) == (n >= 2 && !memcmp(data + n - 2, "aa", 2)));
    const char end[] = "👋👋!";
    assert(GENERATED(unicode)(s) == (n >= sizeof(end) - 1 &&
        !memcmp(data + n - (sizeof(end) - 1), end, sizeof(end) - 1)));
    size_t first = 1;
    while (first + 1 < n && (data[first] != 'a' || data[first + 1] != 'a')) ++first;
    BValue middle = first + 4 <= n && data[0] == 'p' && !memcmp(data + n - 2, "ab", 2)
        ? bsts_string_substring(s, first + 2, n - 2)
        : bsts_string_from_utf8_bytes_static(1, "#");
    assert(bsts_string_equals(GENERATED(between)(s), middle));
    int found = 0;
    for (size_t i = 0; i + 3 <= n; ++i) found |= !memcmp(data + i, "foo", 3);
    assert(GENERATED(contains)(s) == (BValue)found);
    BValue pair = GENERATED(split)(s), expected = hand_split(s);
    for (int j = 0; j < 2; ++j)
        assert(bsts_string_equals(get_struct_index(pair, j), get_struct_index(expected, j)));
    BValue chars = bsts_list_empty();
    for (size_t i = n; i > 0; --i)
        if ((data[i - 1] & 0xc0) != 0x80)
            chars = bsts_list_cons(bsts_string_char_at(s, i - 1), chars);
    assert(GENERATED(listsegment)(chars) == hand_segment(s));
}

static int order(const void *x, const void *y) {
    double a = *(const double *)x, b = *(const double *)y;
    return (a > b) - (a < b);
}

static void bench(const char *name, Probe volatile fn, BValue input, int size, int reps) {
    // Indirect through a volatile pointer to keep every call in the timed loop.
    double samples[5];
    for (int run = -1; run < 5; ++run) {
        clock_t t = clock();
        for (int i = 0; i < reps; ++i) (void)fn(input);
        if (run >= 0) samples[run] = 1e9 * (clock() - t) / CLOCKS_PER_SEC / reps;
    }
    qsort(samples, 5, sizeof(double), order);
    printf("C %s %d %.2f ns/op\n", name, size, samples[2]);
}

int run_main(BValue main_value, int argc, char **argv) {
    (void)main_value;
    (void)argc;
    (void)argv;
#define CHECK(s) check(s, sizeof(s) - 1)
    check_outputs();
    CHECK("👋"); CHECK("\0"); CHECK("€x"); CHECK("áa");
    CHECK(""); CHECK("http://x"); CHECK("no!"); CHECK("foo"); CHECK("aaa");
    CHECK("aaaX"); CHECK("👋aaa"); CHECK("pab"); CHECK("paab!"); CHECK("p👋a\0b");
    CHECK("👋=a=b"); CHECK("=z"); CHECK("a="); CHECK("foo\0a=👋🙂🙂");
    CHECK("foo\0http://aa"); CHECK("👋aaaaa"); CHECK("pba"); CHECK("pab!");
    CHECK("👋👋👋!"); CHECK("x👋👋?"); CHECK("p😀aa\0ab"); CHECK("pxaaa👋ab");
    CHECK("paab"); CHECK("paaab"); CHECK("paaaaab");
    puts("C checks passed");
    bench("one", GENERATED(one), bsts_string_from_utf8_bytes_static(4, "👋"), 1, 300000);
    bench("one_miss", GENERATED(one), bsts_string_from_utf8_bytes_static(5, "👋a"), 2, 300000);
    int miss_reps = argc > 1 ? 300000 : 500;
    for (int n = 64; n <= 256; n *= 2) {
        char bytes[258];
        bytes[0] = 'p';
        memset(bytes + 1, 'a', n);
        BValue miss = bsts_string_from_utf8_bytes_copy(n + 1, bytes);
        bench("segment", GENERATED(segment), miss, n, miss_reps);
        bench("hand_segment", hand_segment, miss, n, 200000);
        bytes[n + 1] = 'b';
        BValue hit = bsts_string_from_utf8_bytes_copy(n + 2, bytes);
        bench("segment_hit", GENERATED(segment), hit, n, 100000);
        bench("hand_segment_hit", hand_segment, hit, n, 100000);
        if (n == 256) {
            bench("prefix", GENERATED(prefix), miss, n, 200000);
            bench("hand_prefix", hand_prefix, miss, n, 200000);
            bench("suffix", GENERATED(suffix), miss, n, 200000);
            bench("hand_suffix", hand_suffix, miss, n, 200000);
            BValue xs = bsts_list_empty();
            for (int i = n + 1; i >= 0; --i)
                xs = bsts_list_cons(bsts_char_from_code_point(bytes[i]), xs);
            bench("listsegment", GENERATED(listsegment), xs, n, 20000);
            bench("hand_list", hand_list, xs, n, 20000);
            char astral[261] = "👋";
            memcpy(astral + 4, bytes, n + 1);
            bench("headtail", GENERATED(headtail), bsts_string_from_utf8_bytes_copy(n + 5, astral), n, 50000);
            bytes[n / 2] = '=';
            BValue pair = bsts_string_from_utf8_bytes_copy(n + 1, bytes);
            bench("split", GENERATED(split), pair, n, 50000);
            bench("hand_split", hand_split, pair, n, 50000);
        }
    }
    return 0;
}
