#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef const char *(*solution_t)(FILE *);

void die(char *msg) {
    puts(msg);
    exit(EXIT_FAILURE);
}

int aoc_main(int argc, char **argv, solution_t p1, solution_t p2) {
    assert(argc >= 1);
    if (argc == 1) die("Expected 1 or 2 arguments");

    const char *mode = argv[1];
    const char *output;

    if (!strcmp(mode, "test_defs")) {
        if (argc != 2) die("Expected exactly 1 argument in 'test_defs' mode");
        output = "[]";
    } else if (!strcmp(mode, "has_facet")) {
        if (argc != 3) die("Expected exactly 2 arguments in 'has_facet' mode");
        const char *facet = argv[2];

        output = (
            (p1 != NULL && !strcmp(facet, "p1")) 
            || (p2 != NULL && !strcmp(facet, "p2"))
        ) ? "y" : "n";
    } else if (!strcmp(mode, "run_facet")) {
        if (argc != 3) die("Expected exactly 2 arguments in 'run_facet' mode");
        const char *facet = argv[2];

        if (p1 != NULL && !strcmp(facet, "p1")) {
            output = p1(stdin);
        } else if (p2 != NULL && !strcmp(facet, "p2")) {
            output = p2(stdin);
        } else {
            printf("Unknown facet %s", facet);
            exit(EXIT_FAILURE);
        }
    }

    fputs(output, stdout);
    return EXIT_SUCCESS;
}