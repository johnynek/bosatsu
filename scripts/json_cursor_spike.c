// Include a generated Bosatsu/Json module. Its main initializes the same
// runtime and GC for the generated parser and the hand-written reference.
#include "parser.c"
#include <math.h>
#include <stdio.h>
#include <string.h>
#include <time.h>

#define GENERATED bsts_glob_Bosatsu_l_Json_l_string__to__Json
#define EQUAL bsts_glob_Bosatsu_l_Json_l_eq__Json
#define TO_FLOAT bsts_glob_Bosatsu_l_Num_l_Float64_l_string__to__Float64

// Match the Bosatsu Json enum layout, including ordered, duplicate keys.
// Zero is a failure sentinel here. Even JNull is a nonzero BValue.
enum { JNull, JBool, JString, JInt, JFloat, JArray, JObject };
typedef struct {
    const char *p, *end;
    char *scratch;
} Reader;

static void whitespace(Reader *r) {
    while (r->p != r->end) {
        switch (*r->p) {
            case ' ': case '\t': case '\r': case '\n': ++r->p; break;
            default: return;
        }
    }
}

static int take(Reader *r, char c) {
    if (r->p == r->end || *r->p != c) return 0;
    ++r->p;
    return 1;
}

static int hex4(Reader *r) {
    if (r->end - r->p < 4) return -1;
    int v = 0;
    for (int i = 0; i < 4; ++i) {
        unsigned char c = *r->p++;
        if (c >= '0' && c <= '9') v = 16 * v + c - '0';
        else if ((c | 32) >= 'a' && (c | 32) <= 'f') v = 16 * v + (c | 32) - 'a' + 10;
        else return -1;
    }
    return v;
}

static BValue read_string(Reader *r) {
    if (!take(r, '"')) return 0;
    size_t used = 0;
    for (;;) {
        // Bosatsu/Json uses is_ascii_control, which also rejects raw DEL.
        const char *start = r->p;
        while (r->p != r->end && (unsigned char)*r->p >= 32 &&
               *r->p != 127 && *r->p != '"' && *r->p != '\\') ++r->p;
        size_t n = (size_t)(r->p - start);
        if (take(r, '"')) {
            if (!used) return bsts_string_from_utf8_bytes_static(n, start);
            memcpy(r->scratch + used, start, n);
            return bsts_string_from_utf8_bytes_copy(used + n, r->scratch);
        }
        if (!take(r, '\\') || r->p == r->end) return 0;
        // Decoding only shrinks the text. Allocate once at the first escape
        // and reuse this buffer for the rest of the document.
        if (!r->scratch) {
            r->scratch = malloc(r->end - start);
            if (!r->scratch) abort();
        }
        memcpy(r->scratch + used, start, n);
        used += n;
        char c = *r->p++;
        switch (c) {
            case '"': case '\\': case '/': break;
            case 'b': c = '\b'; break;
            case 'f': c = '\f'; break;
            case 'n': c = '\n'; break;
            case 'r': c = '\r'; break;
            case 't': c = '\t'; break;
            case 'u': {
                int cp = hex4(r);
                if (cp < 0 || (cp >= 0xdc00 && cp <= 0xdfff)) return 0;
                if (cp >= 0xd800 && cp <= 0xdbff) {
                    if (!take(r, '\\') || !take(r, 'u')) return 0;
                    int low = hex4(r);
                    if (low < 0xdc00 || low > 0xdfff) return 0;
                    cp = 0x10000 + ((cp - 0xd800) << 10) + low - 0xdc00;
                }
                BValue ch = bsts_char_from_code_point(cp);
                size_t width = bsts_tiny_string_len(ch);
                memcpy(r->scratch + used, bsts_tiny_string_data_ptr(&ch), width);
                used += width;
                continue;
            }
            default: return 0;
        }
        r->scratch[used++] = c;
    }
}

static int digit(Reader *r) {
    return r->p != r->end && *r->p >= '0' && *r->p <= '9';
}

static BValue read_number(Reader *r) {
    const char *start = r->p;
    int neg = take(r, '-');
    if (!digit(r)) return 0;
    int64_t acc = *r->p++ - '0';
    if (acc) {
        while (digit(r)) {
            if (r->p - start < 18) acc = 10 * acc + (*r->p - '0');
            ++r->p;
        }
    }
    int decimal = take(r, '.');
    if (decimal) {
        if (!digit(r)) return 0;
        while (digit(r)) ++r->p;
    }
    if (take(r, 'e') || take(r, 'E')) {
        decimal = 1;
        if (!take(r, '+')) take(r, '-');
        if (!digit(r)) return 0;
        while (digit(r)) ++r->p;
    }
    size_t len = (size_t)(r->p - start);
    if (!decimal && len <= 18)
        return alloc_enum1(JInt, bsts_integer_from_int64(neg ? -acc : acc));
    // Use the same arbitrary precision and floating-point conversions.
    BValue token = bsts_string_from_utf8_bytes_static(len, start);
    BValue num = decimal ? TO_FLOAT(token) : bsts_string_to_integer(token);
    return bsts_option_is_some(num)
        ? alloc_enum1(decimal ? JFloat : JInt, bsts_option_get(num)) : 0;
}

static BValue read_value(Reader *r, unsigned depth) {
    whitespace(r);
    if (r->p == r->end || depth > 256) return 0;
    char c = *r->p;
    switch (c) {
        case 'n': case 't': case 'f': {
            size_t n = c == 'f' ? 5 : 4;
            const char *word = c == 'n' ? "null" : c == 'f' ? "false" : "true";
            if ((size_t)(r->end - r->p) < n || memcmp(r->p, word, n)) return 0;
            r->p += n;
            return c == 'n' ? alloc_enum0(JNull) : alloc_enum1(JBool, c == 't');
        }
        case '"': {
            BValue str = read_string(r);
            if (!str) return 0;
            // Bosatsu/Json treats quoted non-finite values specially.
            BValue f = TO_FLOAT(str);
            if (bsts_option_is_some(f) && !isfinite(bsts_float64_to_double(bsts_option_get(f))))
                return alloc_enum1(JFloat, bsts_option_get(f));
            return alloc_enum1(JString, str);
        }
        case '[': case '{': {
            ++r->p;
            int object = c == '{';
            char close = object ? '}' : ']';
            BValue list = bsts_list_empty();
            BValue *next = &list;
            whitespace(r);
            if (!take(r, close)) {
                do {
                    BValue key = 0;
                    if (object) {
                        whitespace(r);
                        key = read_string(r);
                        whitespace(r);
                        if (!key || !take(r, ':')) return 0;
                    }
                    BValue item = read_value(r, depth + 1);
                    if (!item) return 0;
                    if (object) item = alloc_struct2(key, item);
                    // Build in source order, linking only fresh, unpublished cons cells.
                    *next = bsts_list_cons(item, bsts_list_empty());
                    next = BSTS_PTR(BValue, *next) + 1;
                    whitespace(r);
                } while (take(r, ','));
                if (!take(r, close)) return 0;
            }
            return alloc_enum1(object ? JObject : JArray, list);
        }
        default: return read_number(r);
    }
}

static BValue hand_parse(BValue input) {
    BSTS_String_View v = bsts_string_view_ref(&input);
    Reader r = { v.bytes, v.bytes + v.len, NULL };
    BValue value = read_value(&r, 0);
    whitespace(&r);
    free(r.scratch);
    GC_reachable_here(input);
    return value && r.p == r.end ? bsts_option_some(value) : bsts_option_none();
}

typedef BValue (*ParserFn)(BValue);
static volatile BValue sink;

static uint64_t now_ns(void) {
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return (uint64_t)t.tv_sec * 1000000000 + t.tv_nsec;
}

static uint64_t batch(ParserFn volatile parse, BValue input, size_t count) {
    uint64_t start = now_ns();
    for (size_t i = 0; i < count; ++i) sink = parse(input);
    return now_ns() - start;
}

static void measure(const char *path, ParserFn parse, BValue input) {
    GC_gcollect();
    size_t count = 1;
    // Calibrate per implementation and input so each batch lasts several ms.
    while (batch(parse, input, count) < 5000000) count *= 2;
    for (int i = 0; i < 5; ++i) {
        size_t allocated = GC_get_total_bytes();
        uint64_t elapsed = batch(parse, input, count);
        allocated = GC_get_total_bytes() - allocated;
        printf("%s %.3f %.1f\n", path, (double)elapsed / count, (double)allocated / count);
    }
    GC_reachable_here(input);
}

int run_main(BValue main_value, int argc, char **argv) {
    (void)main_value;
    if (argc < 3) return 2;
    int check = !strcmp(argv[1], "check");
    if (!check && strcmp(argv[1], "generated") && strcmp(argv[1], "hand")) return 2;
    ParserFn parse = !strcmp(argv[1], "hand") ? hand_parse : GENERATED;
    for (int i = 2; i < argc; ++i) {
        FILE *file = fopen(argv[i], "rb");
        if (!file || fseek(file, 0, SEEK_END)) return 2;
        long n = ftell(file);
        if (n < 0 || fseek(file, 0, SEEK_SET)) return 2;
        char *bytes = malloc(n + 1);
        if (!bytes || fread(bytes, 1, n, file) != (size_t)n) return 2;
        fclose(file);
        BValue input = bsts_string_from_utf8_bytes_copy(n, bytes);
        free(bytes);
        if (check) {
            BValue a = GENERATED(input), b = hand_parse(input);
            const char *name = strrchr(argv[i], '/');
            int valid = strncmp(name ? name + 1 : argv[i], "bad-", 4) != 0;
            if (bsts_option_is_some(a) != valid || bsts_option_is_some(b) != valid ||
                (valid && !EQUAL(bsts_option_get(a), bsts_option_get(b)))) {
                fprintf(stderr, "%s: expected %d, generated %d, hand %d or unequal trees\n",
                        argv[i], valid, bsts_option_is_some(a), bsts_option_is_some(b));
                return 1;
            }
        } else {
            measure(argv[i], parse, input);
        }
    }
    return 0;
}
