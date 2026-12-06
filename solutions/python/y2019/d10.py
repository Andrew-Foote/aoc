test_inputs = [
    ('example1', '''\
.#..#
.....
#####
....#
...##''', [
        ('best_loc_csv', '3,4'),
        ('p1', 8),
        ('detect_counts_pic', '''\
.7..7
.....
67775
....7
...87'''),
    ]),
    ('example2', '''\
......#.#.
#..#.#....
..#######.
.#.#.###..
.#..#.....
..#....#.#
#..#....#.
.##.#..###
##...#..#.
.#....####''', [
        ('best_loc_csv', '5,8'),
        ('p1', 33),
    ]),
    ('example3', '''\
#.#...#.#.
.###....#.
.#....#...
##.#.#.#.#
....#.#.#.
.##..###.#
..#...##..
..##....##
......#...
.####.###.''', [
        ('best_loc_csv', '1,2'),
        ('p1', 35),
    ]),
    ('example4', '''\
.#..#..###
####.###.#
....###.#.
..###.##.#
##.##.#.#.
....###..#
..#.#..#.#
#..#.#.###
.##...##.#
.....#.#..''', [
        ('best_loc_csv', '6,3'),
        ('p1', 41),
    ]),
    ('example5', '''\
.#..##.###...#######
##.############..##.
.#.######.########.#
.###.#######.####.#.
#####.##.#.##.###.##
..#####..#.#########
####################
#.####....###.#.#.##
##.#################
#####.##.###..####..
..######..##.#######
####.##.####...##..#
.#####..#.######.###
##...#.##########...
#.##########.#######
.####.#.###.###.#.##
....##.##.###..#####
.#.#.###########.###
#.#.#.#####.####.###
###.##.####.##.#..##''', [
            ('best_loc_csv', '11,13'),
            ('p1', 210),
            ('p2', 802),
        ]),
]

from collections import Counter
import itertools as it
import math
from solutions.python.lib.grid2 import Grid, Point, Vec

def parse(ip: str) -> Grid:
    return Grid.parse(ip)

def get_asteroids(grid: Grid) -> set[Point]:
    return {p for p in grid.rect() if grid[p] == '#'}

def can_detect_each_other(grid: Grid, p: Point, q: Point) -> bool:
    dx, dy = q - p
    gcd = math.gcd(dx, dy)
    udisp = Vec(dx // gcd, dy // gcd)
    betweens = [p + i * udisp for i in range(1, gcd)]
    result =  all(grid[between] == '.' for between in betweens)
    return result

def detect_counts(grid: Grid) -> dict[Point, int]:
    asteroids = get_asteroids(grid)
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

def best_loc(grid: Grid) -> Point:
    dc = detect_counts(grid)
    return max(dc.items(), key=lambda p: p[1])[0]

def best_loc_csv(ip: str) -> str:
    grid = parse(ip)
    loc = best_loc(grid)
    return f'{loc.x},{loc.y}'

def p1(ip: str) -> int:
    grid = parse(ip)
    dc = detect_counts(grid)
    return max(dc.items(), key=lambda p: p[1])[1]

def angle_to_north(v: Vec) -> float:
    # atan2(p.y, p.x) would be the angle from east anticlockwise to p
    # we want the angle from north clockwise to p
    # to get this imagine north is east, that's like if we rotate clockwise
    vx, vy = Vec(v.x, v.y).rot_anticlockwise()
    return -math.atan2(-vy, vx)

def sort_by_angle(asteroids: list[Point]) -> list[Point]:
    return sorted(asteroids, key=angle_to_north)

def p2(ip: str) -> int:
    grid = parse(ip)
    laser = best_loc(grid)
    grid[laser] = '.'

    # the laser will vaporize all asteroids it can detect; order doesn't matter
    # except for the last rotation
    # but we can do the ordering anyway
    # we'd have to order the asteroids by their angle relative to (0, -1)...

    vaporize_count = 0

    while True:
        print('full rotation compete')
        detectable_asteroids = sorted([
            ast for ast in get_asteroids(grid)
            if can_detect_each_other(grid, laser, ast)
        ], key=lambda p: angle_to_north(p - laser))

        for ast in detectable_asteroids:
            print(f'vaporizing {ast}, #{vaporize_count + 1}')
            grid[ast] = '.'
            vaporize_count += 1

            if vaporize_count == 200:
                return ast.x * 100 + ast.y
