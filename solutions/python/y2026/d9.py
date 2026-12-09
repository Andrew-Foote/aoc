test_inputs = [
    ('example1', '''\
...#..
......
F...F.
L..7..
......
...#..''', [
        ('reconstruction_lines', '''\
F-7#F7
L.....
F..JF.
L..7..
F.....
L-J#LJ'''),
        ('p1', 290521)
    ])
]

from collections.abc import Iterable

from solutions.python.lib.grid2 import (
    EAST, Grid, NORTH, Point, SOUTH, Vec, WEST
)

# # = obstruction
# . = damaged trace
# | = vertical trace
# - = horizontal trace
# F = 

TRACE_DIR_MAP = {
    '|': frozenset({NORTH, SOUTH}),
    '-': frozenset({EAST, WEST}),
    'F': frozenset({SOUTH, EAST}),
    '7': frozenset({SOUTH, WEST}),
    'L': frozenset({NORTH, EAST}),
    'J': frozenset({NORTH, WEST}),
}

TRACE_DIR_MAP_REV = {dirs: trace for trace, dirs in TRACE_DIR_MAP.items()}

def trace_directions(trace: str) -> frozenset[Vec]:
    return TRACE_DIR_MAP[trace]

def trace_from_directions(directions: Iterable[Vec]) -> str:
    return TRACE_DIR_MAP_REV[frozenset(directions)]

def parse(ip: str) -> Grid:
    return Grid.parse(ip)

def reconstruction(grid: Grid) -> Grid:
    # all traces connect in exactly two directions
    damaged_traces = {p for p in grid.rect() if grid[p] == '.'}

    while True:
        traces_to_add: dict[Point, str] = {}

        for p in damaged_traces:
            directions = {Vec(0, -1), Vec(1, 0), Vec(0, 1), Vec(-1, 0)}
            
            available_directions = {
                d for d in directions
                if p + d in grid.rect() and grid[p + d] != '#'
                and not (
                    grid[p + d] != '.' 
                    and -d not in trace_directions(grid[p + d])
                )
            }

            trace: str | None = None

            if len(available_directions) == 2:
                trace = trace_from_directions(available_directions)

            directions_with_connectible_traces = {
                d for d in available_directions if grid[p + d] != '.'
                and -d in trace_directions(grid[p + d])
            }

            if len(directions_with_connectible_traces) == 2:
                trace = trace_from_directions(
                    directions_with_connectible_traces
                )

            if trace is not None:
                traces_to_add[p] = trace

        if not traces_to_add:
            break

        for p, trace in traces_to_add.items():
            grid[p] = trace
            damaged_traces.remove(p)

    return grid

def reconstruction_lines(ip: str) -> str:
    grid = parse(ip)
    return reconstruction(grid).picture()

PRINTING_TIMES = {
    '|': 2,
    '-': 3,
    'F': 5,
    '7': 7,
    'L': 11,
    'J': 13,
}

def position_factor(p: Point) -> int:
    return 1 + p.y + 1000 * p.x

def printing_time(grid: Grid) -> int:
    total = 0

    for p in grid.rect():
        if grid[p] not in '#.':
            total += PRINTING_TIMES[grid[p]] * position_factor(p)

    return total

def p1(ip: str) -> int:
    grid = reconstruction(parse(ip))
    return printing_time(grid)