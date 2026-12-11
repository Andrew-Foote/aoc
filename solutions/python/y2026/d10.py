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
        ('p1', 48384)
    ])
]

import math
from collections.abc import Generator
from solutions.python.lib.graph import dijkstra
from solutions.python.lib.grid2 import Grid, NESW, Point

def parse(ip: str) -> list[Grid]:
    regions = ip.split('\n\n')
    return [Grid.parse(region) for region in regions]

def ins_count_for_robot(region: Grid, robot: Point) -> int:
    def weighted_children(p: Point) -> Generator[tuple[Point, int]]:
        for d in NESW:
            q = p + d

            if q not in region.rect():
                continue

            if region[q] in '#@':
                continue

            yield (q, 1)

    for node in dijkstra(robot, lambda n: weighted_children(n)):
        if region[node.node] == 'S':
            return node.cost

    assert False

def ins_count_for_region(region: Grid) -> int:
    robots = {p for p in region.rect() if region[p] == '@'}
    return sum(ins_count_for_robot(region, robot) for robot in robots)

def p1(ip: str) -> int:
    regions = parse(ip)
    return math.prod(ins_count_for_region(region) for region in regions)

# . = path
# # = crystal
# @ = robot  (on a path)
# S = shelter

# A robot may occupy a path or shelter, but not a crystal.
# At most one robot can occupy each space.
# We want to move all robots to a shelter using as few instructions as possible.
# Each robot receives its own sequence of instructions which is a up, down, left
# or right movement.
# The sequences of instructions for different robots could in theory interfere
# due to the constraint on robots occupying the same space.
#  (although for the example input, it looks like crystals would block any
#  robtos from interfering with each other)
#  (and that seems to hold for the real input too)
# But the regions are completely independent.
# We want the product of the total number of instructions (over all robots)
# for each region.
# Dijkstra's algorithm?