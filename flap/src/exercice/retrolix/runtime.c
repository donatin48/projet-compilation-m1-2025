#include <stdio.h>
#include <stdint.h>

void observe_int(int64_t x) {
    printf("observe_int: %ld\n", x);
}

int64_t add_eight_int( int64_t n1, int64_t n2, int64_t n3, int64_t n4,
                  int64_t n5,  int64_t n6, int64_t n7, int64_t n8) {
    observe_int(n1);
    observe_int(n2);
    observe_int(n3);
    observe_int(n4);
    observe_int(n5);
    observe_int(n6);
    observe_int(n7);
    observe_int(n8);
    return n1 + n2 + n3 + n4 + n5 + n6 + n7 + n8;
}
