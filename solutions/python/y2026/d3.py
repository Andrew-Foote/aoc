test_inputs = [
    ('example1', '''\
#...#
.....
.....
.....
#...#''', [
        ('p1', 1),
    ]),
    ('example2', '''\
.#..#
.....
.....
.#..#
.....''', [
        ('p1', 1),
    ]),
    ('example3', '''\
.....
.....
.##..
.##..
.....''', [
        ('p1', 1),
    ]),
    ('example4', '''\
#.###
.##.#
##.##
.#.#.
.##.#''', [
        ('p1', 1),
    ]),
#     ('example5', '''\
# #..#
# .##.
# .##.
# #..#''', [
#         ('p1', 2),
#     ]),
#     ('example6', '''\
# #...#
# .....
# ..#.#
# .....
# #.#.#''', [
#         ('p1', 2),
#     ]),
#     ('example7', '''\
# #...#..
# .......
# ..#...#
# .......
# #...#..
# .......
# ..#...#''', [
#         ('p1', 2),
#     ]),
#     ('example8', '''\
# .##..
# .##.#
# .....
# #.##.
# ..##.''', [
#         ('p1', 2),
#     ]),
#     ('example9', '''\
# #.#.#
# .....
# #.#.#
# .....
# #.#.#''', [
#         ('p1', 5),
#     ]),
#     ('example10', '''\
# #####
# #####
# #####
# #####
# #####
# ''', [
#         ('p1', 30),
#     ]),
]

from typing import Literal
import itertools as it

type Grid = list[str]

type Point = tuple[int, int]

def is_square(grid: Grid, tl: Point, br: Point) -> bool:
    tlx, tly = tl
    brx, bry = br
    trx, try_ = brx, tly
    blx, bly = tlx, bry
    return grid[try_][trx] == '#' and grid[bly][blx] == '#'

def p1(ip: str) -> int:
    rows = ip.splitlines()

    # we need to count the number of spaces in the grid
    # squares can share corners. but if two squares share all four corners,
    # they're the same square

    # a square can be determined by a top left corner and a size
    # squares are identical iff their top left corner and size are identical

    # or better, a square is uniquely determined by its top left and top right
    # corners
    # so we can go through all possible pairs of cells where there's a #, and
    # for each one check whether it forms a square

    nrows = len(rows)
    ncols = len(rows[0])

    trees = []

    for rownum, row in enumerate(rows):
        assert len(row) == ncols

        for colnum, col in enumerate(row):
            if col == '#':
                trees.append((colnum, rownum))

    count = 0

    print('trees', trees)

    for tree1, tree2 in it.combinations(trees, 2):
        t1x, t1y = tree1
        t2x, t2y = tree2

        print('checking', tree1, tree2)

        if t1y < t2y and t1x < t2x:
            print('tl bl')
            if is_square(rows, tree1, tree2):
                print('is square')
                count += 1

    return count