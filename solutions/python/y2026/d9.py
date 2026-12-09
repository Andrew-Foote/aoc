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

def reconstruct(grid: Grid) -> None:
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

def reconstruction_pic(ip: str) -> str:
    grid = parse(ip)
    reconstruct(grid)
    return grid.picture()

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
    grid = parse(ip)
    reconstruct(grid)
    return printing_time(grid)

def possible_traces(
    grid: Grid, p: Point, cb: Callable[[Point], str] | None=None
) -> Generator[str]:

    if cb is None:
        cb = lambda p: grid[p]

    assert cb(p) == '.'
    
    available_directions = {
        d for d in NESW if p + d in grid.rect() and cb(p + d) != '#' and not (
            cb(p + d) != '.' 
            and -d not in trace_directions(cb(p + d))
        )
    }

    forced_directions = {
        d for d in available_directions
        if cb(p + d) != '.' and -d in trace_directions(cb(p + d)) 
    }

    if len(forced_directions) >= 3:
        return
        #assert False

    if len(forced_directions) == 2:
        yield trace_from_directions(forced_directions)
        return

    if len(forced_directions) == 1:
        d1 = forced_directions.pop()
        available_directions.remove(d1)

        for d2 in available_directions:
            yield trace_from_directions({d1, d2})

        return

    for d1 in available_directions:
        for d2 in available_directions:
            if d1 != d2:
                yield trace_from_directions({d1, d2})

def repair(grid: Grid) -> None:
    # put a little guy on a random place on the grid which is a non-damaged
    #   trace
    # if he's on a non-damaged trace, he can go either way the trace allows
    # however he must never revisit the same place
    # if he's on a damaged trace, he can put a trace down, though it has to
    # connect to any surrounding traces, and then go either way the trace
    # allows
    # once the man can't move anywhere, we check if he's in the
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
    grid = parse(ip)
    reconstruct(grid)
    repair(grid)
    return grid.picture()

def p2(ip: str) -> int:
    grid = parse(ip)
    reconstruct(grid)
    repair(grid)
    return printing_time(grid)