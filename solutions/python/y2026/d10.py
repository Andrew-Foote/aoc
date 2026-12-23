test_inputs = [
    ('example1', '''\
###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################''', [
        ('p1', 48384),
        ('p2', 21 * 16 * 34)
    ])
]

import math
from collections.abc import Generator
from collections import deque
from solutions.python.lib.graph import dijkstra, gbfs
from solutions.python.lib.grid2 import Grid, NESW, Point

def parse(ip: str) -> list[Grid]:
    regions = ip.split('\n\n')
    return [Grid.parse(region) for region in regions]

def ins_count_for_robot(region: Grid, robot: Point) -> int:
    queue = deque([(robot, 0)])
    visited = {robot}

    while queue:
        p, ins_count = queue.pop()

        if region[p] == 'S':
            return ins_count

        for d in NESW:
            q = p + d

            if q not in region.rect() or region[q] == '#' or q in visited:
                continue

            visited.add(q)
            queue.appendleft((q, ins_count + 1))

    assert False

def ins_count_for_region(region: Grid) -> int:
    robots = {p for p in region.rect() if region[p] == '@'}
    return sum(ins_count_for_robot(region, robot) for robot in robots)

def p1(ip: str) -> int:
    regions = parse(ip)
    return math.prod(ins_count_for_region(region) for region in regions)

def ins_count_for_region_p2(region: Grid) -> int:
    robots = tuple(p for p in region.rect() if region[p] == '@')
    queue = deque([(robots, 0)])
    visited = {robots}

    while queue:
        ps, ins_count = queue.pop()

        if all(region[p] == 'S' for p in ps):
            return ins_count

        for d in NESW:
            qs: list[Point] = []
            any_moved = False

            for p in ps:
                q = p + d

                if q not in region.rect() or region[q] == '#':
                    qs.append(p)
                else:
                    qs.append(q)
                    any_moved = True

            if not any_moved:
                continue

            if (qs_tup := tuple(qs)) not in visited:
                visited.add(qs_tup)
                queue.appendleft((qs_tup, ins_count + 1))

    assert False

def p2(ip: str) -> int:
    regions = parse(ip)
    return math.prod(ins_count_for_region_p2(region) for region in regions)

def region_pic(region: Grid, robots: tuple[Point, ...]) -> str:
    def draw(p: Point) -> str:
        if p in robots:
            return '@'

        if region[p] == '@':
            return '.'

        return region[p]

    return region.rect().picture(draw)
