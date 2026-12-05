test_inputs = [
    ('example1', '''\
.#..#
.....
#####
....#
...##''', [
        # ('best_loc', '3,4'),
        # ('p1', 8),
        ('detect_counts_pic', '''\
.7..7
.....
67775
....7
...87'''),
    ])
]

from collections import Counter
import itertools as it
import math
from solutions.python.lib.grid2 import Grid, Point, Vec

def parse(ip: str) -> Grid:
    return Grid.parse(ip)

def can_detect_each_other(grid: Grid, p: Point, q: Point) -> bool:
    dx, dy = q - p
    gcd = math.gcd(dx, dy)
    udisp = Vec(dx // gcd, dy // gcd)
    betweens = [p + i * udisp for i in range(1, gcd)]
    result =  all(grid[between] == '.' for between in betweens)
    return result

def detect_counts(grid: Grid) -> dict[Point, int]:
    asteroids = {p for p in grid.rect() if grid[p] == '#'}
    asteroid_pairs = it.combinations(asteroids, 2)
    counts: Counter[Point] = Counter()

    for p, q in asteroid_pairs:
        if can_detect_each_other(grid, p, q):
            counts[p] += 1
            counts[q] += 1

    return {
        asteroid: counts[asteroid] for asteroid in asteroids
    }

def detect_counts_pic(ip: str) -> str:
    grid = parse(ip)
    dc = detect_counts(grid)
    return grid.rect().picture(lambda p: str(dc[p]) if p in dc else '.')

def best_loc(ip: str) -> str:
    grid = parse(ip)
    dc = detect_counts(grid)
    loc = max(dc.items(), key=lambda p: p[1])[0]
    return f'{loc.x},{loc.y}'

def p1(ip: str) -> int:
    grid = parse(ip)
    dc = detect_counts(grid)
    return max(dc.items(), key=lambda p: p[1])[1]