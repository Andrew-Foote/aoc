#include <assert.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct id_with_count {
    long id;
    int count;
} id_with_count_t;

int cmp_ids_with_counts(const void *a, const void *b) {
    id_with_count_t arg1 = *(const id_with_count_t *)a;
    id_with_count_t arg2 = *(const id_with_count_t *)b;

    if (arg1.count < arg2.count) return 1;
    if (arg1.count > arg2.count) return -1;
    return 0;
}

void die(const char *msg) {
    puts(msg);
    exit(EXIT_FAILURE);
}

const char *p1(FILE *input) {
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

    qsort(ids, id_count, sizeof(id_with_count_t), cmp_ids_with_counts);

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

int main(int argc, char **argv) { 
    assert(argc >= 1);
    if (argc == 1) die("Expected 1 or 2 arguments");

    const char *mode = argv[1];

    if (!strcmp(mode, "test_defs")) {
        if (argc != 2) die("Expected exactly 1 argument in 'test_defs' mode");
        puts(TEST_DEFS);
    } else if (!strcmp(mode, "has_facet")) {
        if (argc != 3) die("Expected exactly 2 arguments in 'has_facet' mode");
        const char *facet = argv[2];

        if (!strcmp(facet, "p1")) {
            puts("y");
        } else {
            puts("n");
        }
    } else if (!strcmp(mode, "run_facet")) {
        if (argc != 3) die("Expected exactly 2 arguments in 'run_facet' mode");
        const char *facet = argv[2];

        if (!strcmp(facet, "p1")) {
            fputs(p1(stdin), stdout);
        } else {
            printf("Unknown facet %s", facet);
            exit(EXIT_FAILURE);
        }
    }

    return EXIT_SUCCESS;
}