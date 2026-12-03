test_inputs = [
    ('example1', '''\
#...#
.....
.....
.....
#...#''', [
        ('p1', 1),
        ('p2', 1),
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
    ('example5', '''\
#..#
.##.
.##.
#..#''', [
        ('p1', 2),
    ]),
    ('example6', '''\
#...#
.....
..#.#
.....
#.#.#''', [
        ('p1', 2),
    ]),
    ('example7', '''\
#...#..
.......
..#...#
.......
#...#..
.......
..#...#''', [
        ('p1', 2),
    ]),
    ('example8', '''\
.##..
.##.#
.....
#.##.
..##.''', [
        ('p1', 2),
    ]),
    ('example9', '''\
#.#.#
.....
#.#.#
.....
#.#.#''', [
        ('p1', 5),
    ]),
    ('example10', '''\
#####
#####
#####
#####
#####''', [
        ('p1', 30),
    ]),
    ('example11', '''\
.#...
....#
.....
#....
...#.''', [
        ('p2', 1)
    ]),
    ('example12', '''\
..#..
.....
#...#
.....
..#..''', [
        ('p2', 1)
    ]),
    ('example13', '''\
....#..
.......
#......
.......
......#
.......
..#....''', [
        ('p2', 1)
    ]),
    ('example14', '''\
#..#..#
.......
.......
#..#..#
.......
.......
#..#..#''', [
        ('p2', 6)
    ]),
    ('example15', '''\
..#....
....#..
.#....#
...#...
#....#.
..#....
....#..''', [
        ('p2', 6)
    ]),
    ('example16', '''\
#.###
.##.#
##.##
.#.#.
.##.#''', [
        ('p2', 5)
    ]),
    ('example17', '''\
#######
#######
#######
#######
#######
#######
#######''', [
        ('p2', 196)
    ]),
]

from typing import Literal
import itertools as it
import math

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

    count = 0

    for rownum, row in enumerate(rows):
        assert len(row) == ncols

        for colnum, col in enumerate(row):
            if col == '#':
                max_size = min(nrows - rownum, ncols - colnum)

                for size in range(1, max_size):
                    tl = (colnum, rownum)
                    brx = colnum + size
                    bry = rownum + size
                    br = (brx, bry)

                    if rows[bry][brx] == '#':
                        if is_square(rows, tl, br):
                            count += 1

    return count

# what if we take 3-tuples of points and try to determine whether the
# resulting lines are perp?

def eucdist(p1: Point, p2: Point) -> float:
    x1, y1 = p1
    x2, y2 = p2
    return math.sqrt((x2 - x1)**2 + (y2 - y1)**2)

def vecadd(p1: Point, p2: Point) -> Point:
    x1, y1 = p1
    x2, y2 = p2
    return (x2 + x1, y2 + y1)

def vecdiff(p1: Point, p2: Point) -> Point:
    x1, y1 = p1
    x2, y2 = p2
    return (x1 - x2, y1 - y2)

def dotprod(p1: Point, p2: Point) -> int:
    x1, y1 = p1
    x2, y2 = p2
    return x1 * x2 + y1 * y2

def p2(ip: str) -> int:
    # if we choose top left and top right then bottom left and bottom right
    # are determined

    # this time the square can be rotated. i think we can still a similar
    # approach, the difference is the opposite corner may now be in any
    # downward direction, not just towards the bottom right.

    rows = ip.splitlines()

    nrows = len(rows)
    ncols = len(rows[0])

    trees = []

    for rownum, row in enumerate(rows):
        assert len(row) == ncols

        for colnum, col in enumerate(row):
            if col == '#':
                trees.append((colnum, rownum))

    print('trees', trees)

    tree_triples = it.permutations(trees, 3)

    squares: set[frozenset[Point]] = set()

    for t1, t2, t3 in tree_triples:
        dist1 = eucdist(t1, t3)
        dist2 = eucdist(t2, t3)

        if dist1 != dist2:
            continue

        disp1 = vecdiff(t1, t3)
        disp2 = vecdiff(t2, t3)

        if dotprod(disp1, disp2):
            continue

        # ok, these three points form a square with t3 as the corner
        # in the middle
        # but how do we find the fourth corner?
        # (we need to know it for deduping, probably)
        # but maybe we can dedupe with just three corners
        # because we know that if two squares share 

        t4 = vecadd(t2, vecdiff(t1, t3))
        t4x, t4y = t4

        if 0 <= t4x < ncols and 0 <= t4y < nrows and rows[t4y][t4x] == '#':
            square = frozenset((t1, t2, t3, t4))
            squares.add(square)

    return len(squares)