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
from collections.abc import Generator, Iterable
from collections import deque
from dataclasses import dataclass, field
import heapq
import itertools as it
from solutions.python.lib.graph import dijkstra, gbfs
from solutions.python.lib.grid2 import Grid, NESW, Point

def parse(ip: str) -> list[Grid]:
    regions = ip.split('\n\n')
    return [Grid.parse(region) for region in regions]

def neighbours(region: Grid, p: Point) -> Generator[Point]:
    for d in NESW:
        q = p + d

        if q in region.rect() and region[q] != '#':
            yield q

def ins_count_to_shelter_from(region: Grid, start: Point) -> int:
    frontier = {start}
    seen = {start}

    for ins_count in it.count():
        new_frontier: set[Point] = set()

        for p in frontier:
            if region[p] == 'S':
                return ins_count

            for q in neighbours(region, p):
                if q not in seen:
                    seen.add(q)
                    new_frontier.add(q)

        if not new_frontier:
            break

        frontier = new_frontier

    assert False

def ins_count_from_robots_to_shelters(region: Grid) -> int:
    robots = {p for p in region.rect() if region[p] == '@'}
    return sum(ins_count_to_shelter_from(region, robot) for robot in robots)

def p1(ip: str) -> int:
    regions = parse(ip)
    
    return math.prod(
        ins_count_from_robots_to_shelters(region) for region in regions
    )

def neighbours_p2(
    region: Grid, ps: tuple[Point, ...]
) -> Generator[tuple[Point, ...]]:

    for d in NESW:
        qs: list[Point] = []
        any_moved = False

        for p in ps:
            q = p + d

            if q in region.rect() and region[q] != '#':
                any_moved = True
                qs.append(q)
            else:
                qs.append(p)

        if any_moved:
            yield tuple(qs)

@dataclass(slots=True, order=True)
class Node:
    positions: tuple[Point, ...] = field(compare=False)
    ins_count_to_shelter_lb: int

def ins_count_from_robots_to_shelters_p2(region: Grid) -> int:
    ins_count_to_shelter_from_map = {
        p: ins_count_to_shelter_from(region, p) for p in region.rect()
        if region[p] in '@.S'
    }
    
    robots = tuple(p for p in region.rect() if region[p] == '@')
    
    queue = [Node(robots, max(
        ins_count_to_shelter_from_map[robot] for robot in robots
    ))]

    heapq.heapify(queue)
    visited = {robots}

    ins_count_to = {robots: 0}

    while queue:
        node = heapq.heappop(queue)
        ps = node.positions
        ins_count = ins_count_to[ps]

        if all(region[p] == 'S' for p in ps):
            return ins_count

        for qs in neighbours_p2(region, ps):
            if qs not in visited:
                new_ins_count = ins_count + 1

                if qs not in ins_count_to or new_ins_count < ins_count_to[qs]:
                    ins_count_to[qs] = new_ins_count

                    heapq.heappush(queue, Node(qs, new_ins_count + max(
                        ins_count_to_shelter_from_map[q] for q in qs
                    )))

    assert False

def p2(ip: str) -> int:
    regions = parse(ip)
    
    return math.prod(
        ins_count_from_robots_to_shelters_p2(region) for region in regions
    )

def region_pic(region: Grid, robots: tuple[Point, ...]) -> str:
    def draw(p: Point) -> str:
        if p in robots:
            return '@'

        if region[p] == '@':
            return '.'

        return region[p]

    return region.rect().picture(draw)
