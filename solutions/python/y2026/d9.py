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

@dataclass
class LayeredGrid:
    base: Grid
    layers: ChainMap[Point, str]

    def __getitem__(self, p: Point) -> str:
        return self.layers.get(p, self.base[p])

    def new_child(self, m: dict[Point, str]) -> Self:
        return self.__class__(self.base, self.layers.new_child(m))

    def rect(self) -> Rect:
        return self.base.rect()

    def picture(self) -> str:
        return self.base.rect().picture(lambda p: self[p])
    
    @property
    def area(self) -> int:
        return self.base.area

def parse(ip: str) -> LayeredGrid:
    return LayeredGrid(Grid.parse(ip), ChainMap())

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

def trace_from_dirs(dirs: Iterable[Vec]) -> str:
    return DIRS_FROM_TRACE[frozenset(dirs)]

def trace_time(trace: str) -> int:
    return TRACE_TIMES[trace]

def position_factor(p: Point) -> int:
    return 1 + p.y + 1000 * p.x

def printing_time(grid: LayeredGrid) -> int:
    total = 0

    for p in grid.rect():
        tile = grid[p]

        if tile not in '#.':
            total += trace_time(tile) * position_factor(p)

    return total

def tile_compatibility(t1: str, t2: str, d: Vec) -> int:
    """Returns a compatibility score for the two given tiles, assuming the
    second is adjacent to and in the given direction from the first. The score
    is 0 if this would be an impossible state, 1 if it's a possible state but
    the tiles can't be connected along this direction, 2 if it the tiles can be
    connected but currently aren't, and 3 if the tiles are already connected."""

    if t1 == '#':
        if t2 not in '#.' and -d in trace_dirs(t2):
            return 0
        
        return 1
    
    if t2 == '#':
        if t1 not in '#.' and d in trace_dirs(t1):
            return 0
        
        return 1

    if t1 == '.':
        if t2 != '.' and -d not in trace_dirs(t2):
            return 1

        return 2

    if t2 == '.':
        if t1 != '.' and d not in trace_dirs(t1):
            return 1

        return 2

    if d in trace_dirs(t1) and -d in trace_dirs(t2):
        return 3

    if d not in trace_dirs(t1) and -d not in trace_dirs(t2):
        return 1

    return 0

def pos_compatibility(grid: LayeredGrid, p: Point, q: Point) -> int:
    d = q - p

    if d not in NESW:
        raise ValueError(f'points are not adjacent')

    if p not in grid.rect():
        t = grid[q]

        if t not in '#.' and -d in trace_dirs(t):
            return 0

        return 1

    if q not in grid.rect():
        t = grid[p]

        if t not in '#.' and d in trace_dirs(t):
            return 0

        return 1

    return tile_compatibility(grid[p], grid[q], d)

def possible_traces(grid: LayeredGrid, p: Point) -> Generator[str]:
    assert grid[p] == '.', p

    for trace in TRACES:
        if all(
            pos_compatibility(grid.new_child({p: trace}), p, p + d) > 0 
            for d in NESW
        ):
            yield trace

def reconstruct(
    grid: LayeredGrid, damaged: set[Point] | None=None
) -> tuple[LayeredGrid, set[Point]]:

    if damaged is None:
        damaged = {p for p in grid.rect() if grid[p] == '.'}
    else:
        damaged = damaged.copy()

    replacements: dict[Point, str] = {}
    grid = grid.new_child(replacements)

    while True:
        new_replacements: dict[Point, str] = {}

        for p in damaged:
            traces = list(possible_traces(grid, p))

            if len(traces) == 1:
                new_replacements[p] = traces[0]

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

def continue_path(grid: LayeredGrid, path: list[Point]) -> list[Point]:
    assert len(path) >= 2
    new_path = path.copy()

    while True:
        endpoint = new_path[-1]
    
        adjacents = [
            endpoint + dir_ for dir_ in NESW 
            if pos_compatibility(grid, endpoint, endpoint + dir_) >= 2
            and endpoint + dir_ not in new_path
        ]

        if len(adjacents) != 1:
            break

        new_path.append(adjacents[0])

    return new_path

def possible_repairs(
    grid: LayeredGrid, damaged: set[Point], path: list[Point]
) -> Generator[tuple[LayeredGrid, set[Point], list[Point]]]:

    p = path[-1]

    if grid[p] != '.':
        # this means the path has closed the loop and we're done
        return

    for trace in possible_traces(grid, p):
        # ensure new trace is connected to the path
        if path[-2] - p not in trace_dirs(trace):
            continue

        child_grid = grid.new_child({p: trace})
        child_damaged = damaged - {p}
        child_path = continue_path(child_grid, path)

        # if len(child_path) == len(path):
        #     print(f'path cannot be continued so wont work')
        #     continue

        child_grid, child_damaged = reconstruct(child_grid, child_damaged)
        child_path = continue_path(child_grid, child_path)
        yield child_grid, child_damaged, child_path

def get_viable_start(grid: LayeredGrid) -> tuple[Point, Point]:
    for p in grid.rect():
        if grid[p] not in '#.':
            for d in NESW:
                q = p + d

                if grid[q] not in '#.' and pos_compatibility(grid, p, q) == 3:
                    return p, q

    assert False

def repair(grid: LayeredGrid) -> LayeredGrid:
    # The path needs to pass through every non-obstructed tile.
    desired_length = sum(1 for p in grid.rect() if grid[p] != '#')
    grid, damaged = reconstruct(grid)
    path = list(get_viable_start(grid))
    path = continue_path(grid, path)

    for grid, damaged, path in dfs(
        (grid, damaged, path), 
        lambda args: possible_repairs(*args)
    ):        
        if not damaged and len(path) == desired_length:
            return grid
            
    assert False, 'no viable repair found...'

def repair_pic(ip: str) -> str:
    grid = parse(ip)
    grid = repair(grid)
    return grid.picture()

def p2(ip: str) -> int:
    grid = parse(ip)
    grid = repair(grid)
    return printing_time(grid)