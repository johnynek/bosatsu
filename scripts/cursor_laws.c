// The Scala oracle emits two lists of (predicate, input) pairs in laws.c.
#include "laws.c"
#include <stdio.h>

int run_main(BValue groups, int argc, char **argv) {
    (void)argc;
    (void)argv;
    size_t count = 0;
    for (int form = 0; form < 2; ++form) {
        BValue xs = get_struct_index(groups, form);
        size_t i = 0;
        while (!bsts_list_is_empty(xs)) {
            BValue pair = bsts_list_head(xs);
            if (!call_fn1(get_struct_index(pair, 0), get_struct_index(pair, 1))) {
                fprintf(stderr, "C equivalence failure in %s case %zu\n",
                        form ? "List[Char]" : "String", i);
                return 1;
            }
            xs = bsts_list_tail(xs);
            ++i;
        }
        if (!i || (form && i != count)) return 1;
        count = i;
    }
    printf("C equivalence checks passed on %zu pairs\n", count);
    return 0;
}
