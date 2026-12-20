#include <assert.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "aoc.h"

typedef struct id_with_count {
    long id;
    int count;
} id_with_count_t;

int cmp_ids_most_common_first(const void *a, const void *b) {
    id_with_count_t arg1 = *(id_with_count_t *)a;
    id_with_count_t arg2 = *(id_with_count_t *)b;

    if (arg1.count < arg2.count) return 1;
    if (arg1.count > arg2.count) return -1;
    return 0;
}

int cmp_ids_least_common_first(const void *a, const void *b) {
    return -cmp_ids_most_common_first(a, b);
}

char *solve(FILE *input, int (*cmp)(const void *, const void *)) {
    char line[8];

    size_t id_count = 0;
    size_t ids_space = 16;
    id_with_count_t *ids = malloc(ids_space * sizeof(id_with_count_t));
    if (ids == NULL) die("Failed to initialize dynamic array of IDs");

    while (fgets(line, sizeof line, input) != NULL) {
        char *end;
        long id = strtol(line, &end, 10);

        if (end == line) {
            printf("Invalid ID %s\n", line);
            exit(EXIT_FAILURE);
        }

        bool found = false;

        for (size_t i = 0; i < id_count; ++i) {
            if (ids[i].id == id) {
                found = true;
                ++ids[i].count;
            }
        }

        if (!found) {
            if (id_count >= ids_space) {
                ids_space = id_count * 2;
                ids = realloc(ids, ids_space * sizeof(id_with_count_t));
                if (ids == NULL) die("Failed to expand dynamic array of IDs");
            }

            ids[id_count].id = id;
            ids[id_count].count = 1;
            ++id_count;
        }
    }

    if (ferror(input)) die("Failed to read input");
    assert(feof(input));

    qsort(ids, id_count, sizeof(id_with_count_t), cmp);

    assert(id_count >= 3);
    long id1 = ids[0].id;
    long id2 = ids[1].id;
    long id3 = ids[2].id;
    long answer = id1 * id2 * id3;

    char *answer_s = malloc(16);
    if (answer_s == NULL) die("Failed to allocate space for answer string");

    if (snprintf(answer_s, 16, "%ld", answer) >= 16)
        die("Not enough space allocated for answer string");

    return answer_s;
}

char *p1(FILE *input) {
    return solve(input, cmp_ids_most_common_first);
}

char *p2(FILE *input) {
    return solve(input, cmp_ids_least_common_first);
}

int main(int argc, char **argv) { 
    return aoc_main(argc, argv, p1, p2);
}