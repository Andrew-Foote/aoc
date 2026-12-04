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
from solutions.python.lib.grid2 import Point, Grid, Rect, Vec

def parse(ip: str) -> Grid:
    return Grid.parse(ip)

def has_trees_at_corners(grid: Grid, rect: Rect) -> bool:
    return all(grid[corner] == '#' for corner in rect.inner_corners())

def p1(ip: str) -> int:
    grid = parse(ip)
    count = 0

    for tl in grid.rect():
        if grid[tl] == '#':
            max_size = min(grid.height - tl.y, grid.width - tl.x)

            for size in range(2, max_size + 1):
                br = tl + Vec(size, size)
                square = Rect(tl, br)
                
                if has_trees_at_corners(grid, square):
                    count += 1

    return count

# Given two distinct points p and q, there are exactly two squares such that the
# line from p to q comprises a side of the square:
#
# - One square is obtained by taking the displacement vector from p to q,
#   rotating it clockwise, and adding the result to both p and q to get the
#   other two points.
#
# - One square is obtained by taking the displacement vector from p to q,
#   rotating it anticlockwise, and adding the result to both p and q to get the
#   other two points.

def squares_from_edge(p: Point, q: Point) -> tuple[
    tuple[Point, Point], tuple[Point, Point]
]:
    disp = q - p

    return (
        (p + disp.rot_clockwise(), q + disp.rot_clockwise()),
        (p + disp.rot_anticlockwise(), q + disp.rot_anticlockwise())
    )

def p2(ip: str) -> int:
    grid = parse(ip)
    trees = set(p for p in grid.rect() if grid[p] == '#')
    edges = set(it.combinations(trees, 2))
    squares: set[frozenset[Point]] = set()

    while edges:
        p, q = edges.pop()

        for r, s in squares_from_edge(p, q):
            if (
                r in grid.rect() and s in grid.rect()
                and ((r, s) in edges or (s, r) in edges)
            ):
                squares.add(frozenset((p, q, r, s)))

    return len(squares)