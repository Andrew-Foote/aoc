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
from dataclasses import dataclass, field
import heapq
import itertools as it
from solutions.python.lib.grid2 import Grid, NESW, Point

def parse(ip: str) -> list[Grid]:
    regions = ip.split('\n\n')
    return [Grid.parse(region) for region in regions]

def neighbours(region: Grid, p: Point) -> Generator[Point]:
    for d in NESW:
        q = p + d

        if q in region.rect() and region[q] != '#':
            yield q

def ins_counts(region: Grid) -> Generator[tuple[Point, int]]:
    """Yields (p, c) tuples where p is a point from which a shelter can be
    reached, and c is the minimum number of instructions required to reach a
    shelter. The tuples with the smallest c-values are yielded first."""

    frontier = {p for p in region.rect() if region[p] == 'S'}
    seen = frontier.copy()

    for ins_count in it.count():
        new_frontier: set[Point] = set()

        for p in frontier:
            yield (p, ins_count)

            for q in neighbours(region, p):
                if q not in seen:
                    seen.add(q)
                    new_frontier.add(q)

        if not new_frontier:
            break

        frontier = new_frontier

def ins_count(region: Grid) -> int:
    return sum(
        ins_count for p, ins_count in ins_counts(region) if region[p] == '@'
    )

def p1(ip: str) -> int:
    return math.prod(ins_count(region) for region in parse(ip))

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

def ins_count_p2(region: Grid) -> int:
    ins_count_to_shelter_from = dict(ins_counts(region))
    robots = tuple(p for p in region.rect() if region[p] == '@')
    
    queue = [Node(robots, max(
        ins_count_to_shelter_from[robot] for robot in robots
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
                        ins_count_to_shelter_from[q] for q in qs
                    )))

    assert False

def p2(ip: str) -> int:
    return math.prod(ins_count_p2(region) for region in parse(ip))

def region_pic(region: Grid, robots: tuple[Point, ...]) -> str:
    def draw(p: Point) -> str:
        if p in robots:
            return '@'

        if region[p] == '@':
            return '.'

        return region[p]

    return region.rect().picture(draw)
