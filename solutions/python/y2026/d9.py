test_inputs = [
    ('example1', '''\
...#..
......
F...F.
L..7..
......
...#..''', [
        ('reconstruction_pic', '''\
F-7#F7
L.....
F..JF.
L..7..
F.....
L-J#LJ'''),
        ('p1', 290521),
        ('repair_pic', '''\
F-7#F7
L7|FJ|
FJLJFJ
L7F7L7
FJ|L7|
L-J#LJ'''),
        ('p2', 662985)
    ]),
    ('example2', '''\
F-7
|#|
L-J''', [
        ('p1', 50104),
    ]),
    ('example3', '''\
..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........''', [
        ('reconstruction_pic', '''\
F7F-.....7
|||F..|L..
..||FJL-..
...LJF-..J
L..7#L..-7
F..JF-.F7|
|F7#L..|||
|||F...JLJ
||||..---7
LJLJL----J'''),
        ('p1', 1853455),
        ('repair_pic', '''\
F7F-7F7F-7
|||FJ||L7|
||||FJL-J|
|LJLJF---J
L--7#L---7
F--JF-7F7|
|F7#L7||||
|||F7|LJLJ
|||||L---7
LJLJL----J'''),
        ('p2', 2663193)
    ])
]

from collections.abc import Generator
from enum import Enum
from solutions.python.lib.grid2 import (
    EAST, Grid, NESW, NORTH, Point, SOUTH, Vec, WEST
)
from solutions.python.lib.unionfind import UnionFind
from typing import assert_never, Literal, TypeGuard

# ok let's try a different approach for p2
# we start with the idea that each trace on the grid is part of a unique path
# the path must not be a loop, unless it runs through the whole grid
#

def parse(ip: str) -> Grid:
    return Grid.parse(ip)

Trace = Literal['|', '-', 'F', '7', 'L', 'J']
TRACES: list[Trace] = ['|', '-', 'F', '7', 'L', 'J']

def is_trace(tile: str) -> TypeGuard[Trace]:
    return tile in TRACES

def trace_dirs(trace: Trace) -> tuple[Vec, Vec]:
    match trace:
        case '|': return NORTH, SOUTH
        case '-': return EAST, WEST
        case 'F': return EAST, SOUTH
        case '7': return SOUTH, WEST
        case 'L': return NORTH, EAST
        case 'J': return NORTH, WEST
        case _: assert_never(trace)

def trace_time(trace: Trace) -> int:
    match trace:
        case '|': return 2
        case '-': return 3
        case 'F': return 5
        case '7': return 7
        case 'L': return 11
        case 'J': return 13
        case _: assert_never(trace)

def position_factor(p: Point) -> int:
    return 1 + p.y + 1000 * p.x

def printing_time(grid: Grid) -> int:
    total = 0

    for p in grid.rect():
        tile = grid[p]

        if is_trace(tile):
            total += trace_time(tile) * position_factor(p)

    return total

def get_allowed_traces(grid: Grid, p: Point) -> Generator[Trace]:
    for trace in TRACES:
        # The trace is allowed if it is good in each of the four directions.
        for d in NESW:
            q = p + d
            outgoing = d in trace_dirs(trace)

            # If there's no adjacent tile in the direction, or the adjacent tile
            # is an obstruction, then the trace is good in the direction iff it # doesn't have an outgoing connection in that direction.

            if q not in grid.rect():
                if outgoing: break
                continue

            tile = grid[q]

            if tile == '#':
                if outgoing: break
                continue

            # If the adjacent tile is another trace, the trace is good in the
            # direction iff either the first trace does have an outgoing 
            # connection in the direction and the other trace likewise has an
            # outgoing connection in the opposite direction, or

            if is_trace(tile) and outgoing != (-d in trace_dirs(tile)):
                break

        else:
            yield trace

def get_forced_trace(grid: Grid, p: Point) -> Trace | None:
    possible = list(get_allowed_traces(grid, p))

    if len(possible) == 1:
        return possible[0]

    return None

def get_forced_trace_p2(
    grid: Grid, paths: UnionFind[Point], p: Point
) -> Trace | None:

    possible = list(get_allowed_traces(grid, p))

    if len(possible) != 1:
        return None

    candidate = possible[0]

    connected_neighbours: list[Point] = []

    for d in NESW:
        q = p + d

        if q not in grid.rect():
            continue

        tile = grid[q]

        if not is_trace(tile):
            continue
        
        if d in trace_dirs(candidate) and -d in trace_dirs(tile):
            connected_neighbours.append(q)

    assert len(connected_neighbours) <= 2, (p, connected_neighbours)

    if len(connected_neighbours) >= 2:
        n1, n2 = connected_neighbours
        
        if paths.find(n1) == paths.find(n2):
            return None

    return candidate

def reconstruct(grid: Grid) -> None:
    while True:
        made_change = False
        
        for p in grid.rect():
            if grid[p] == '.':
                trace = get_forced_trace(grid, p)

                if trace is not None:
                    grid[p] = trace
                    made_change = True

        if not made_change:
            break

def reconstruction_pic(ip: str) -> str:
    grid = parse(ip)
    reconstruct(grid)
    return grid.picture()

def p1(ip: str) -> int:
    grid = parse(ip)
    reconstruct(grid)
    return printing_time(grid)

def add_trace_to_paths(grid: Grid, paths: UnionFind[Point], p: Point) -> None:
    tile = grid[p]
    assert is_trace(tile)

    for d in trace_dirs(tile):
        q = p + d

        if q not in grid.rect():
            continue

        adj_tile = grid[q]

        if is_trace(adj_tile) and -d in trace_dirs(adj_tile):
            paths.add_pair(p, q)

def repair(grid: Grid) -> None:
    paths = UnionFind(p for p in grid.rect() if is_trace(grid[p]))

    for p in grid.rect():
        if is_trace(grid[p]):
            add_trace_to_paths(grid, paths, p)
    
    while True:
        made_change = False
        
        for p in grid.rect():
            if grid[p] == '.':
                trace = get_forced_trace_p2(grid, paths, p)

                if trace is not None:
                    grid[p] = trace
                    add_trace_to_paths(grid, paths, p)
                    made_change = True

        if not made_change:
            break

def repair_pic(ip: str) -> str:
    grid = parse(ip)
    repair(grid)
    return grid.picture()

def p2(ip: str) -> int:
    grid = parse(ip)
    repair(grid)
    print(grid.picture())
    return printing_time(grid)