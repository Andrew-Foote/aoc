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

from collections import ChainMap
from collections.abc import Callable, Generator, Iterable
from dataclasses import dataclass
from typing import Self
from solutions.python.lib.grid2 import (
    EAST, Grid, NESW, NORTH, Point, Rect, SOUTH, Vec, WEST
)
from solutions.python.lib.graph import dfs, bfs
from solutions.python.lib.unionfind import UnionFind

TRACES = '|-F7LJ'

TRACE_DIRS = {
    '|': frozenset({NORTH, SOUTH}),
    '-': frozenset({EAST, WEST}),
    'F': frozenset({SOUTH, EAST}),
    '7': frozenset({SOUTH, WEST}),
    'L': frozenset({NORTH, EAST}),
    'J': frozenset({NORTH, WEST}),
}

TRACE_TIMES = {
    '|': 2,
    '-': 3,
    'F': 5,
    '7': 7,
    'L': 11,
    'J': 13,
}

DIRS_FROM_TRACE = {dirs: trace for trace, dirs in TRACE_DIRS.items()}

def trace_dirs(trace: str) -> frozenset[Vec]:
    return TRACE_DIRS[trace]

def trace_time(trace: str) -> int:
    return TRACE_TIMES[trace]

def trace_from_dirs(dirs: Iterable[Vec]) -> str:
    return DIRS_FROM_TRACE[frozenset(dirs)]

def position_factor(p: Point) -> int:
    return 1 + p.y + 1000 * p.x

@dataclass
class LayeredGrid:
    base: Grid
    layers: ChainMap[Point, str]

    def __getitem__(self, p: Point) -> str:
        return self.layers.get(p, self.base[p])

    def rect(self) -> Rect:
        return self.base.rect()

    def picture(self) -> str:
        return self.base.rect().picture(lambda p: self[p])

    def new_child(self, m: dict[Point, str]) -> Self:
        return self.__class__(self.base, self.layers.new_child(m))

def parse(ip: str) -> LayeredGrid:
    return LayeredGrid(Grid.parse(ip), ChainMap())

def printing_time(grid: LayeredGrid) -> int:
    total = 0

    for p in grid.rect():
        tile = grid[p]

        if tile not in '#.':
            total += trace_time(tile) * position_factor(p)

    return total

def get_connection_status(grid: LayeredGrid, pos: Point, dir_: Vec) -> int:
    dst = pos + dir_

    if dst not in grid.rect():
        return 0

    tile = grid[dst]

    if tile == '#':
        return 0

    if tile != '.':
        if -dir_ in trace_dirs(tile):
            return 2
        else:
            return 0

    return 1

def is_connectible(grid: LayeredGrid, pos: Point, dir_: Vec) -> bool:
    return get_connection_status(grid, pos, dir_) != 0

def is_connected(grid: LayeredGrid, pos: Point, dir_: Vec) -> bool:
    return get_connection_status(grid, pos, dir_) == 2

def reconstruct(
    grid: LayeredGrid, damaged: set[Point] | None=None
) -> tuple[LayeredGrid, set[Point]]:

    if damaged is None:
        damaged = {p for p in grid.rect() if grid[p] == '.'}

    replacements: dict[Point, str] = {}
    grid = grid.new_child(replacements)

    while True:
        new_replacements: dict[Point, str] = {}

        for p in damaged:
            connected_dirs: set[Vec] = set()
            connectible_dirs: set[Vec] = set()

            for d in NESW:
                connection_status = get_connection_status(grid, p, d)

                if connection_status == 2:
                    connected_dirs.add(d)
                    connectible_dirs.add(d)

                if connection_status == 1:
                    connectible_dirs.add(d)

            trace: str | None = None

            if len(connected_dirs) >= 2:
                trace = trace_from_dirs(connected_dirs)
            elif len(connectible_dirs) == 2:
                trace = trace_from_dirs(connectible_dirs)
            else:
                trace = None

            if trace is not None:
                new_replacements[p] = trace

        if not new_replacements:
            break

        for p, trace in new_replacements.items():
            damaged.remove(p)
            replacements[p] = trace

    return grid, damaged

def reconstruction_pic(ip: str) -> str:
    grid = parse(ip)
    grid, _ = reconstruct(grid)
    return grid.picture()

def p1(ip: str) -> int:
    grid = parse(ip)
    grid, _ = reconstruct(grid)
    return printing_time(grid)

def possible_traces(grid: LayeredGrid, pos: Point) -> Generator[str]:
    assert grid[pos] == '.'

    for trace in TRACES:
        if all(is_connectible(grid, pos, d) for d in trace_dirs(trace)):
            yield trace

def possible_repairs(
    grid: LayeredGrid, damaged: set[Point]
) -> Generator[tuple[LayeredGrid, set[Point]]]:

    for p in damaged:
        for trace in possible_traces(grid, p):
            child_grid = grid.new_child({p: trace})
            child_damaged = damaged - {p}
            yield reconstruct(child_grid, child_damaged)

def repair(grid: LayeredGrid) -> LayeredGrid:
    grid, damaged = reconstruct(grid)

    for grid, damaged in dfs(
        (grid, damaged), 
        lambda args: possible_repairs(*args)
    ):
        if not damaged:
            return grid

    assert False

def repair_pic(ip: str) -> str:
    grid = parse(ip)
    grid = repair(grid)
    return grid.picture()

def p2(ip: str) -> int:
    grid = parse(ip)
    grid = repair(grid)
    return printing_time(grid)