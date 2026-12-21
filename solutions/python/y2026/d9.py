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
        # ('p2', 662985)
    ]),
#     ('example2', '''\
# F-7
# |#|
# L-J''', [
#         ('p1', 50104),
#     ]),
#     ('example3', '''\
# ..........
# .|.F..|...
# ..|....-..
# ...L.F-..J
# L...#...-.
# .....-...|
# ..7#L..|..
# |.........
# ..||..-.-.
# ..........''', [
#         ('reconstruction_pic', '''\
# F7F-.....7
# |||F..|L..
# ..||FJL-..
# ...LJF-..J
# L..7#L..-7
# F..JF-.F7|
# |F7#L..|||
# |||F...JLJ
# ||||..---7
# LJLJL----J'''),
#         ('p1', 1853455),
#         ('repair_pic', '''\
# F7F-7F7F-7
# |||FJ||L7|
# ||||FJL-J|
# |LJLJF---J
# L--7#L---7
# F--JF-7F7|
# |F7#L7||||
# |||F7|LJLJ
# |||||L---7
# LJLJL----J'''),
#         ('p2', 2663193)
#     ])
]

from collections.abc import Generator
from enum import Enum
from solutions.python.lib.grid2 import (
    EAST, Grid, NESW, NORTH, Point, SOUTH, Vec, WEST
)
from solutions.python.lib.unionfind import UnionFind
from typing import assert_never, Literal, TypeGuard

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
        for d in NESW:
            q = p + d
            outgoing = d in trace_dirs(trace)

            if q not in grid.rect():
                if outgoing: break
                continue

            tile = grid[q]

            if tile == '#':
                if outgoing: break
                continue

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
    grid: Grid, paths: UnionFind[Point], total_size: int, p: Point
) -> Trace | None:

    possible = list(get_allowed_traces(grid, p))
    if p == Point(1, 2): print(possible, paths.as_sets().values())
    filtered: list[Trace] = []

    for candidate in possible:
        connected_neighbours: list[Point] = []

        for d in trace_dirs(candidate):
            q = p + d
            assert q in grid.rect()

            tile = grid[q]
            assert tile != '#'

            connected_neighbours.append(q)

        n1, n2 = connected_neighbours
        g1 = paths.find(n1)
        g2 = paths.find(n2)
        if p == Point(1, 2):
            print(g1)
            print(g2)

        if g1 == g2 and paths.size_dict[g1] != total_size and (grid[n1] == '.' or grid[n2] == '.'):
            continue

        filtered.append(candidate)

    if len(filtered) == 1:
        return filtered[0]

    return None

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

def grid_pic_with_paths(grid: Grid, paths: UnionFind[Point]) -> str:
    groups = paths.as_sets()
    group_reps = sorted(groups.keys(), key=lambda k: -len(groups[k]))
    group_ids = {g: i for i, g in enumerate(group_reps)}

    def draw(p: Point) -> str:
        tile = grid[p]

        if tile == '#':
            return '#'
        
        group = paths.find(p)
        group_id = group_ids[group]

        if group_id >= 256:
            return tile
        else:
            return f'\x1b[48;5;{group_id}m{tile}\x1b[0m'

    return grid.rect().picture(draw)

def add_trace_to_paths(grid: Grid, paths: UnionFind[Point], p: Point) -> None:
    tile = grid[p]
    assert is_trace(tile)
    paths.add_singleton(p)

    for d in trace_dirs(tile):
        q = p + d

        if q not in grid.rect():
            continue

        adj_tile = grid[q]

        if adj_tile == '#':
            continue

        paths.union(p, q)

        # if is_trace(adj_tile) and -d in trace_dirs(adj_tile):
        #     paths.union(p, q)

def repair(grid: Grid) -> None:
    # we need to accommodate backtracking here
    # so we will be doing dfs over a state consisting of the grid, and the
    # current paths union-find structure
    # we're only using union + size directlyr
    reconstruct(grid)

    path_points = [p for p in grid.rect() if grid[p] != '#']
    paths = UnionFind(path_points)
    total_size = len(path_points)

    for p in grid.rect():
        if is_trace(grid[p]):
            add_trace_to_paths(grid, paths, p)

    print('initia statre before reapir')
    print(grid_pic_with_paths(grid, paths))

    while True:
        print('NEW ITERATION')
        made_change = False
        
        for p in grid.rect():
            if grid[p] == '.':
                trace = get_forced_trace_p2(grid, paths, total_size, p)

                if p == Point(1, 2):
                    print('HEEEBAJA', trace)


                if trace is not None:
                    grid[p] = trace
                    add_trace_to_paths(grid, paths, p)
                    made_change = True
                    print(f'added {trace} at {p}, new grid:')
                    print(grid_pic_with_paths(grid, paths))
                    input()

        if not made_change:
            break

    print(paths.as_sets())
    assert len(paths.as_sets()) == 1

def repair_pic(ip: str) -> str:
    grid = parse(ip)
    repair(grid)
    return grid.picture()

def p2(ip: str) -> int:
    grid = parse(ip)
    repair(grid)
    return printing_time(grid)