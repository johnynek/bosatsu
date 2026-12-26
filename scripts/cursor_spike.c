// Compile with the directory containing the generated probe.c on the include path.
#include "probe.c"
#include <assert.h>
#include <stdio.h>
#include <string.h>
#include <time.h>

#define GENERATED(name) bsts_glob_CursorProbe_l_##name
typedef BValue (*Probe)(BValue);

static BValue hand_prefix(BValue s) {
    if (bsts_is_immediate(s)) return 0;
    const BSTS_String *v = BSTS_CONST_PTR(BSTS_String, s);
    return v->len >= 7 && !memcmp(v->bytes, "http://", 7);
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

static BValue hand_one(BValue s) {
    return bsts_string_equals(s, bsts_char_from_code_point(0x1f44b));
}

static BValue hand_headtail(BValue s) {
    BSTS_String_View v = bsts_string_view_ref(&s);
    if (!v.len) return alloc_struct2(bsts_char_from_code_point('?'), s);
    unsigned char c = (unsigned char)v.bytes[0];
    size_t n;
    BValue ch;
    if (c < 0x80) { n = 1; ch = bsts_tiny_string_from_bytes(1, v.bytes); }
    else if (c < 0xe0) { n = 2; ch = bsts_tiny_string_from_bytes(2, v.bytes); }
    else if (c < 0xf0) { n = 3; ch = bsts_tiny_string_from_bytes(3, v.bytes); }
    else { n = 4; ch = bsts_tiny_string_from_bytes(4, v.bytes); }
    return alloc_struct2(ch, bsts_string_from_utf8_bytes_static(v.len - n, v.bytes + n));
}

static BValue hand_contains(BValue s) {
    BSTS_String_View v = bsts_string_view_ref(&s);
    const char *p = v.bytes, *end = p + v.len;
    while (end - p >= 3) {
        p = memchr(p, 'f', end - p - 2);
        if (!p) break;
        if (p[1] == 'o' && p[2] == 'o') return 1;
        ++p;
    }
    return 0;
}

static BValue hand_between(BValue s) {
    BSTS_String_View v = bsts_string_view_ref(&s);
    if (v.len >= 5 && v.bytes[0] == 'p' && !memcmp(v.bytes + v.len - 2, "ab", 2)) {
        for (size_t i = 1; i <= v.len - 4; i++)
            if (!memcmp(v.bytes + i, "aa", 2)) return bsts_string_from_utf8_bytes_static(v.len - i - 4, v.bytes + i + 2);
    }
    return bsts_string_from_utf8_bytes_static(1, "#");
}

static BValue hand_overlap(BValue s) {
    BSTS_String_View v = bsts_string_view_ref(&s);
    return v.len >= 2 && !memcmp(v.bytes + v.len - 2, "aa", 2);
}

static BValue hand_unicode(BValue s) {
    if (bsts_is_immediate(s)) return 0;
    const BSTS_String *v = BSTS_CONST_PTR(BSTS_String, s);
    return v->len >= 9 && !memcmp(v->bytes + v->len - 9, "👋👋!", 9);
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
    return alloc_struct2(bsts_string_from_utf8_bytes_static(i, v.bytes),
                         bsts_string_from_utf8_bytes_static(v.len - i - 1, eq + 1));
}

static void check_outputs(void) {
    BValue s = bsts_string_from_utf8_bytes_static(6, "a👋b");
    // Even one code point may be behind a pointer.
    static const BSTS_String wave = BSTS_STATIC_STRING_INIT(4, "👋");
    assert(GENERATED(one)(BSTS_VALUE_FROM_PTR(&wave)));
    BValue x = bsts_cursor_position(7), y = bsts_cursor_position(8);
    BValue tail = bsts_cursor_position(9);
    assert(!bsts_cursor_next(s, 6, 0, &x, NULL, &tail));
    assert(bsts_cursor_index(tail) == 9);
    assert(bsts_cursor_position(0) == bsts_integer_from_int(0));
    assert(bsts_cursor_index(bsts_cursor_position(BSTS_STRING_MAX_LEN)) == BSTS_STRING_MAX_LEN);
    assert(bsts_cursor_position(BSTS_STRING_MAX_LEN) > bsts_cursor_position(BSTS_STRING_MAX_LEN - 1));
    assert(!bsts_cursor_find(BSTS_CURSOR_PREFIX, s, 0, SIZE_MAX, "b", 1, &x, &y));
    assert(!bsts_cursor_find(BSTS_CURSOR_SUFFIX, s, 1, SIZE_MAX, "a👋b", 6, &x, &y));
    assert(!bsts_cursor_find(BSTS_CURSOR_ANYWHERE, s, 1, 5, "b", 1, &x, &y));
    assert(!bsts_cursor_next(s, 6, 0, &x, &y, NULL));
    assert(!bsts_cursor_next(s, 1, 1, &x, &y, NULL)); // one more character follows
    assert(!bsts_cursor_matches(s, "a", 1, "👋", 4, "👋b", 5, &x, &y));
    assert(!bsts_cursor_matches(s, "a", 1, "x", 1, "b", 1, &x, &y));
    assert(bsts_cursor_index(x) == 7 && bsts_cursor_index(y) == 8);
    assert(bsts_cursor_matches(s, "", 0, "👋", 4, "", 0, &x, &y));
    assert(x == bsts_char_from_code_point('a') && y == bsts_char_from_code_point('b'));
    assert(bsts_cursor_next(s, 1, 0, NULL, NULL, &tail) && tail == y);
    assert(bsts_cursor_matches(s, "a", 1, "", 0, "b", 1, NULL, &y));
    assert(y == bsts_char_from_code_point(0x1f44b));
    assert(bsts_cursor_find(BSTS_CURSOR_PREFIX, s, 1, 5, "👋", 4, &x, &y));
    assert(bsts_cursor_index(x) == 1 && bsts_cursor_index(y) == 5);
    assert(bsts_cursor_find(BSTS_CURSOR_SUFFIX, s, 0, 5, "👋", 4, &x, &y));
    assert(bsts_cursor_index(x) == 1 && bsts_cursor_index(y) == 5);
    assert(bsts_cursor_find(BSTS_CURSOR_ANYWHERE, s, 1, 5, "👋", 4, &x, &y));
    assert(bsts_cursor_index(x) == 1 && bsts_cursor_index(y) == 5);
    assert(bsts_cursor_next(s, bsts_cursor_index(x), 0, &y, &x, NULL));
    assert(y == bsts_char_from_code_point(0x1f44b) && bsts_cursor_index(x) == 5);
    assert(bsts_cursor_next(s, bsts_cursor_index(x), 1, &y, &x, NULL));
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
    BValue ref = hand_headtail(s);
    assert(get_struct_index(ht, 0) == get_struct_index(ref, 0));
    assert(bsts_string_equals(get_struct_index(ht, 1), get_struct_index(ref, 1)));
    assert(GENERATED(one)(s) == hand_one(s));
    assert(GENERATED(overlap)(s) == hand_overlap(s));
    assert(GENERATED(unicode)(s) == hand_unicode(s));
    assert(GENERATED(contains)(s) == hand_contains(s));
    assert(bsts_string_equals(GENERATED(between)(s), hand_between(s)));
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
    assert(hand_list(chars) == hand_segment(s));
}

static int order(const void *x, const void *y) {
    double a = *(const double *)x, b = *(const double *)y;
    return (a > b) - (a < b);
}

static double time_batch(Probe volatile fn, const BValue *inputs, int mask, int reps) {
    // The same indirect call for both implementations prevents hoisting.
    clock_t t = clock();
    if (mask) {
        for (int i = 0; i < reps; ++i) (void)fn(inputs[i & mask]);
    } else {
        BValue input = inputs[0];
        for (int i = 0; i < reps; ++i) (void)fn(input);
    }
    return 1e9 * (clock() - t) / CLOCKS_PER_SEC / reps;
}

static void compare(const char *name, Probe generated, Probe hand, const BValue *inputs,
                    int mask, int size, int reps) {
    enum { runs = 9 };
    double gen[runs], ref[runs], ratios[runs];
    time_batch(generated, inputs, mask, reps);
    time_batch(hand, inputs, mask, reps);
    for (int i = 0; i < runs; ++i) {
        if (i % 2) ref[i] = time_batch(hand, inputs, mask, reps);
        gen[i] = time_batch(generated, inputs, mask, reps);
        if (!(i % 2)) ref[i] = time_batch(hand, inputs, mask, reps);
        ratios[i] = gen[i] / ref[i];
    }
    qsort(gen, runs, sizeof(double), order);
    qsort(ref, runs, sizeof(double), order);
    qsort(ratios, runs, sizeof(double), order);
    printf("C %s %d %.2f ns/op hand %.2f ns/op %+.1f%%\n",
        name, size, gen[runs/2], ref[runs/2], 100 * (ratios[runs/2] - 1));
}

static void bench(const char *name, Probe generated, Probe hand, BValue input, int size, int reps) {
    compare(name, generated, hand, &input, 0, size, reps);
}

// Mix lengths, branch outcomes, tiny/heap storage and delimiter positions.
// Build the corpus and check the references outside the timed region.
static void mixed(void) {
    enum { count = 1024 };
    BValue inputs[count];
    uint32_t state = 42;
    for (int i = 0; i < count; ++i) {
        state = state * 1664525u + 1013904223u;
        unsigned kind = (state >> 10) & 63;
        char data[256];
        size_t len = (state >> 16) % ((kind & 1) ? 257 : 16);
        memset(data, 'z', len);
        if (len >= 3) {
            data[0] = (kind & 2) ? 'p' : 'x';
            data[len - 1] = (kind & 4) ? 'b' : '!';
            data[1 + (state >> 8) % (len - 2)] = (kind & 8) ? 'a' : '=';
        }
        if (len >= 7 && (kind & 16)) memcpy(data, "http://", 7);
        if (len >= 4 && (kind & 32)) memcpy(data, "👋", 4);
        BValue s = inputs[i] = bsts_string_from_utf8_bytes_copy(len, data);
        assert(GENERATED(segment)(s) == hand_segment(s));
        assert(GENERATED(prefix)(s) == hand_prefix(s));
        BValue split = GENERATED(split)(s), ref = hand_split(s);
        for (int j = 0; j < 2; ++j)
            assert(bsts_string_equals(get_struct_index(split, j), get_struct_index(ref, j)));
    }
    compare("prefix_mix", GENERATED(prefix), hand_prefix, inputs, count - 1, count, 500000);
    compare("segment_mix", GENERATED(segment), hand_segment, inputs, count - 1, count, 500000);
    compare("split_mix", GENERATED(split), hand_split, inputs, count - 1, count, 100000);
}

int run_main(BValue main_value, int argc, char **argv) {
    (void)main_value;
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
    bench("one", GENERATED(one), hand_one, bsts_string_from_utf8_bytes_static(4, "👋"), 1, 500000);
    bench("one_miss", GENERATED(one), hand_one, bsts_string_from_utf8_bytes_static(5, "👋a"), 2, 500000);
    int spike = argc > 1;
    mixed();
    for (int n = 64; n <= 256; n *= 2) {
        char bytes[258];
        bytes[0] = 'p';
        memset(bytes + 1, 'a', n);
        BValue miss = bsts_string_from_utf8_bytes_copy(n + 1, bytes);
        bench("segment", GENERATED(segment), hand_segment, miss, n, spike ? 500000 : 10000);
        bytes[n + 1] = 'b';
        BValue hit = bsts_string_from_utf8_bytes_copy(n + 2, bytes);
        bench("segment_hit", GENERATED(segment), hand_segment, hit, n, 300000);
        if (n == 256) {
            bench("prefix", GENERATED(prefix), hand_prefix, miss, n, 500000);
            bench("suffix", GENERATED(suffix), hand_suffix, miss, n, 500000);
            bench("contains", GENERATED(contains), hand_contains, miss, n, 200000);
            bench("between", GENERATED(between), hand_between, hit, n, 200000);
            bench("overlap", GENERATED(overlap), hand_overlap, miss, n, spike ? 500000 : 5000);
            BValue xs = bsts_list_empty();
            for (int i = n + 1; i >= 0; --i)
                xs = bsts_list_cons(bsts_char_from_code_point(bytes[i]), xs);
            bench("listsegment", GENERATED(listsegment), hand_list, xs, n, 20000);
            char astral[261] = "👋";
            memcpy(astral + 4, bytes, n + 1);
            BValue text = bsts_string_from_utf8_bytes_copy(n + 5, astral);
            bench("headtail", GENERATED(headtail), hand_headtail, text, n, 200000);
            bytes[n / 2] = '=';
            BValue pair = bsts_string_from_utf8_bytes_copy(n + 1, bytes);
            bench("split", GENERATED(split), hand_split, pair, n, 200000);
            memcpy(bytes, "http://", 7);
            memcpy(bytes + n - 4, "foo!", 4);
            BValue url = bsts_string_from_utf8_bytes_copy(n, bytes);
            bench("prefix_hit", GENERATED(prefix), hand_prefix, url, n, 500000);
            bench("suffix_hit", GENERATED(suffix), hand_suffix, url, n, 500000);
            bench("contains_late", GENERATED(contains), hand_contains, url, n, 200000);
            for (int i = 0; i < n; i += 4) memcpy(bytes + i, "👋", 4);
            bytes[n] = '!';
            BValue waves = bsts_string_from_utf8_bytes_copy(n + 1, bytes);
            bench("unicode", GENERATED(unicode), hand_unicode, waves, n, spike ? 500000 : 10000);
        }
    }
    return 0;
}
