#include <stdio.h>
#include <stdlib.h>

void *smalloc(size_t size) {
    void *ptr = malloc(size);

    if (ptr == NULL && size != 0) {
        fputs("Allocation failure", stderr);
        abort();
    }

    return ptr;
}

const char *ltostr(long n, size_t size) {
    char *s = smalloc(size);
    size_t reqsize = snprintf(s, size, "%ld", n) + 1;

    if (reqsize > size) {
        fprintf(
            stderr, 
            "itostr argument requires buffer of size %zu but was only given"
            " one of size %zu", 
            reqsize, size
        );
        abort();
    }

    return s;
}
