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

from collections.abc import Callable, Generator, Iterable
from solutions.python.lib.grid2 import (
    EAST, Grid, NESW, NORTH, Point, SOUTH, Vec, WEST
)
from solutions.python.lib.graph import dfs, bfs
from solutions.python.lib.unionfind import UnionFind

def parse(ip: str) -> Grid:
    return Grid.parse(ip)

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

def printing_time(grid: Grid) -> int:
    total = 0

    for p in grid.rect():
        tile = grid[p]

        if tile not in '#.':
            total += trace_time(tile) * position_factor(p)

    return total

def get_connection_status(grid: Grid, pos: Point, dir_: Vec) -> int:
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

def is_connectible(grid: Grid, pos: Point, dir_: Vec) -> bool:
    return get_connection_status(grid, pos, dir_) != 0

def is_connected(grid: Grid, pos: Point, dir_: Vec) -> bool:
    return get_connection_status(grid, pos, dir_) == 2

def reconstruct(grid: Grid) -> set[Point]:
    damaged_traces = {p for p in grid.rect() if grid[p] == '.'}

    while True:
        traces_to_add: dict[Point, str] = {}

        for p in damaged_traces:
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
                traces_to_add[p] = trace

        if not traces_to_add:
            break

        for p, trace in traces_to_add.items():
            grid[p] = trace
            damaged_traces.remove(p)

    return damaged_traces

def reconstruction_pic(ip: str) -> str:
    grid = parse(ip)
    reconstruct(grid)
    return grid.picture()

def p1(ip: str) -> int:
    grid = parse(ip)
    reconstruct(grid)
    return printing_time(grid)

# def possible_traces(
#     grid: Grid, p: Point, cb: Callable[[Point], str] | None=None
# ) -> Generator[str]:

#     if cb is None:
#         cb = lambda p: grid[p]

#     assert cb(p) == '.'
    
#     available_directions = {
#         d for d in NESW if p + d in grid.rect() and cb(p + d) != '#' and not (
#             cb(p + d) != '.' 
#             and -d not in trace_dirs(cb(p + d))
#         )
#     }

#     forced_directions = {
#         d for d in available_directions
#         if cb(p + d) != '.' and -d in trace_dirs(cb(p + d)) 
#     }

#     if len(forced_directions) >= 3:
#         return
#         #assert False

#     if len(forced_directions) == 2:
#         yield trace_from_dirs(forced_directions)
#         return

#     if len(forced_directions) == 1:
#         d1 = forced_directions.pop()
#         available_directions.remove(d1)

#         for d2 in available_directions:
#             yield trace_from_dirs({d1, d2})

#         return

#     for d1 in available_directions:
#         for d2 in available_directions:
#             if d1 != d2:
#                 yield trace_from_dirs({d1, d2})

def possible_traces(grid: Grid, pos: Point) -> Generator[str]:
    assert grid[pos] == '.'

    for trace in TRACES:
        if all(is_connectible(grid, pos, d) for d in trace_dirs(trace)):
            yield trace

def repair(grid: Grid, damaged_traces: set[Point]) -> None:
    # given a grid and a point representing a damaged trace, we should be able 
    # to compute the viable traces that could be added at that point
    #
    # once we've decided on a trace, we can sub it in to the grid, then use
    # reconstruct() to fill in the grid further
    # so we have a tree of branching choices, where the result of each choice
    #   is a grid
    #     probably want to make reconstruct not in-place...

    # 


    # put a little guy on a random place on the grid which is a non-damaged
    #   trace
    # if he's on a non-damaged trace, he can go either way the trace allows
    # however he must never revisit the same place
    # if he's on a damaged trace, he can put a trace down, though it has to
    # connect to any surrounding traces, and then go either way the trace
    # allows
    # once the man can't move anywhere, we check if 
    # (a) he's adjacent to his original place
    # (b) the only thing preventing him from moving back to his original place
    #     is the visited check
    # we'll search over all possible sequences of actions the man can take,
    # a

    # the state of the little man can be represented as a point plus


    damaged_traces = {p for p in grid.rect() if grid[p] == '.'}
    damaged_traces_uf = UnionFind(damaged_traces)

    for p in damaged_traces:
        for d in NESW:
            if p + d in damaged_traces:
                damaged_traces_uf.union(p, p + d)

    groups = damaged_traces_uf.as_sets()
    group_ids = list(groups.keys())
    group_id_to_index = {id_: index for index, id_ in enumerate(group_ids)}

    def draw(p: Point) -> str:
        if p in damaged_traces:
            group_id = damaged_traces_uf.find(p)
            index = group_id_to_index[group_id]
            return chr(174 + index)

        return ' '

    print('---\n' + grid.rect().picture(draw))

    
    # now that we have the regions, i think we can just iterate over all
    # possibilities within each region
    # this is just searching a tree where the nodes are sets of assignments of
    # traces to points within the region

    for group_id in group_ids:
        group_index = group_id_to_index[group_id]
        print(f'handling group {group_id} ({chr(174 + group_index)})')
        group = groups[group_id]

        def children(node: dict[Point, str]) -> Generator[dict[Point, str]]:
            def cb(q: Point) -> str:
                return node[q] if q in node else grid[q]

            print(f'considering this grid:\n{grid.rect().picture(cb)}')
            input()

            ps = group - set(node.keys())
            psts = [(p, list(possible_traces(grid, p, cb))) for p in ps]
            psts.sort(key=lambda t: -len(t[1]))

            for p, traces in psts:
                for trace in traces:
                    yield {**node, p: trace}

            # for p in group - set(node.keys()):
            #     for trace in possible_traces(grid, p, cb):
            #         yield {**node, p: trace}

        mlerk: dict[Point, str] = {}

        for assignment in dfs(mlerk, children):
            print(assignment)
            if len(assignment) == len(group):
                for q, trace in assignment:
                    print(q)
                    grid[q] = trace

                    # ah, we need to prohibit closed loops
                    # 

                break

def repair_pic(ip: str) -> str:
    return 0
    grid = parse(ip)
    reconstruct(grid)
    repair(grid)
    return grid.picture()

def p2(ip: str) -> int:
    return 0
    grid = parse(ip)
    reconstruct(grid)
    repair(grid)
    return printing_time(grid)