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

import functools as ft

from collections import ChainMap, defaultdict, deque
from collections.abc import Callable, Generator, Iterable
from dataclasses import dataclass
from typing import Self
from solutions.python.lib.grid2 import (
    EAST, Grid, NESW, NORTH, Point, Rect, SOUTH, Vec, WEST
)
from solutions.python.lib.graph import dfs, bfs
from solutions.python.lib.unionfind import UnionFind

@dataclass(eq=False)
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

    def picture_with_path(self, path: 'Path') -> str:
        def draw(p: Point) -> str:
            if p in path:
                return f'\033[94m{self[p]}\033[0m'

            return self[p]

        return self.base.rect().picture(draw)

    @property
    def width(self) -> int:
        return self.base.width

    @property
    def height(self) -> int:
        return self.base.height
    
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

@ft.cache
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
            if (
                trace == 'F' and grid[p + EAST] == '7'
                and grid[p + SOUTH] == 'L' and grid[p + SOUTH + EAST] == 'J'
            ) or (
                trace == '7' and grid[p + WEST] == 'F'
                and grid[p + SOUTH] == 'J' and grid[p + SOUTH + WEST] == 'L'
            ) or (
                trace == 'L' and grid[p + EAST] == 'J'
                and grid[p + NORTH] == 'F' and grid[p + NORTH + EAST] == '7'
            ) or (
                trace == 'J' and grid[p + WEST] == 'L'
                and grid[p + NORTH] == '7' and grid[p + NORTH + WEST] == 'F'
            ):
                continue
            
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

@dataclass
class Path:
    visited: ChainMap[Point, bool]
    coda: deque[Point]

    def __init__(self, ps: Iterable[Point]=()) -> None:
        visited: dict[Point, bool] = {}
        coda: deque[Point] = deque(maxlen=2)

        for p in ps:
            visited[p] = True
            coda.append(p)

        self.visited = ChainMap(visited)
        self.coda = coda

    def __len__(self) -> int:
        return len(self.visited)

    def __contains__(self, p: Point) -> bool:
        return p in self.visited

    def __getitem__(self, i: int) -> Point:
        if i in (-1, -2):
            return self.coda[i]

        raise ValueError(
            'Path objects only remember the order of the last two items'
        )

    def extended_copy(self, ps: Iterable[Point]) -> Self:
        visited: dict[Point, bool] = {}
        coda = self.coda.copy()

        for p in ps:
            visited[p] = True
            coda.append(p)

        result = self.__class__()
        result.visited = self.visited.new_child(visited)
        result.coda = coda
        return result

def continue_path(grid: LayeredGrid, path: Path) -> Path:
    assert len(path) >= 2
    continuation: list[Point] = [path[-1]]

    while True:
        p = continuation[-1]

        if grid[p] == '.':
            break

        qs: list[Point] = []

        for d in NESW:
            q = p + d

            if pos_compatibility(grid, p, q) < 2:
                continue

            if q in path or q in continuation:
                continue

            qs.append(q)

        if len(qs) != 1:
            break

        continuation.append(qs[0])

    return path.extended_copy(continuation)

def possible_repairs(
    grid: LayeredGrid, damaged: set[Point], path: Path,
    damaged_groups: dict[Point, set[Point]]
) -> Generator[tuple[LayeredGrid, set[Point], Path]]:

    p = path[-1]

    if grid[p] != '.':
        # print(f'loop closed at {p}')
        # print(grid.picture_with_path(path))
        # this means the path has closed the loop and we're done
        return
    
    for trace in possible_traces(grid, p):
        child_grid = grid.new_child({p: trace})
        # we need to remove p from the damaged_group it belongs to
        # it is possible this will then split the damaged_group
        child_damaged = damaged - {p}
        child_path = continue_path(child_grid, path)
        # if we only pass in the part of the grid we need, that should speed
        # this up massively
        # print(len(child_path), 'starting reconstruction...')
        damaged_group = child_damaged & damaged_groups[p]
        child_grid, child_damaged_group = reconstruct(child_grid, damaged_group)
        child_damaged = child_damaged - (damaged_group - child_damaged_group)
        child_path = continue_path(child_grid, child_path)
        # print(len(child_path), 'finished reconstruction')

        if not chkpath(child_grid, child_path, p):
            # print(grid.picture_with_path(path))
            continue
        
        yield child_grid, child_damaged, child_path

def chkpath(grid: LayeredGrid, path: Path, p: Point) -> bool:

    # We can't hit the same side twice without having already hit all the 
    # non-obstructed tiles in between, I think?

    side_data = {
        'left': (0, None), 'right': (grid.width - 1, None),
        'top': (None, 0), 'bottom': (None, grid.height - 1)
    }

    def is_on_side(q: Point, side: str) -> bool:
        req_x, req_y = side_data[side]

        if req_x is None:
            return q[1] == req_y

        if req_y is None:
            return q[0] == req_x

        assert False

    side_points: defaultdict[str, set[int]] = defaultdict(set)

    for q in path.visited:
        for side_name, (req_x, req_y) in side_data.items():
            if req_x is None and q.y == req_y:
                side_points[side_name].add(q.x)
            elif req_y is None and q.x == req_x:
                side_points[side_name].add(q.y)

    def check_side(side):
        if is_on_side(p, side) or True:
            req_x, req_y = side_data[side]
            ssp = sorted(side_points[side])

            if not ssp:
                return True

            mp = min(ssp)
            np = max(ssp)

            if req_x is None:
                for r in range(mp + 1, np):
                    if r not in ssp and grid[Point(r, req_y)] != '#':
                        print(f'HIT {side.upper()} SIDE TWICE')
                        return False
            elif req_y is None:
                for r in range(mp + 1, np):
                    if r not in ssp and grid[Point(req_x, r)] != '#':
                        print(f'HIT {side.upper()} SIDE TWICE')
                        return False

        return True

    for side in ('right', 'top', 'bottom'):
        if not check_side(side):
            return False

    def check_corner(corner):
        side1, side2 = corner.split('-')
        _, req_y = side_data[side1]
        req_x, _ = side_data[side2]
        corner_point = Point(req_x, req_y)

        if corner_point not in path:
            if len(side_points[side1]) > 1 and len(side_points[side2]) > 1:
                print(f'HIT {side1} AND {side2} WITHOUT CORNER')
                return False

        return True

    for corner in ('top-right', 'bottom-right'):
        if not check_corner(corner):
            return False

    return True

    # If the path is continuous and covers all non-obstructed tiles, then we
    # can't get from one side of the grid to another without visiting the
    # adjacent corner tile(s). We can use this to prune the tree.

    # no need to worry about top left corner as we always start there

    if (
        Point(grid.width - 1, 0) not in path
        and p.x == grid.width - 1
        and any(q.y == 0 for q in path.visited)
    ):
        print('BAZINGA!')
        return False

    if (
        Point(grid.width - 1, grid.height - 1) not in path
        and p.y == grid.height - 1 
        and any(q.x == grid.width - 1 for q in path.visited)
    ):
        print('BAZONGA!')
        return False

    if (
        Point(0, grid.height - 1) not in path
        and p.x == 0
        and any(q.y == grid.height - 1 for q in path.visited)
    ):
        print('BAZUNGA!')
        return False

    # hmm... if the path closes up, that could block off a lot of places
    #
    # |L-----7
    # L7...F-J
    #  |...L--7
    #  L------J
    # can we do something with that?

    return True

def get_viable_start(grid: LayeredGrid) -> tuple[Point, Point]:
    for p in grid.rect():
        if grid[p] not in '#.':
            for d in NESW:
                q = p + d

                if grid[q] not in '#.' and pos_compatibility(grid, p, q) == 3:
                    return p, q

    assert False

def repair(grid: LayeredGrid) -> LayeredGrid:    
    grid, damaged = reconstruct(grid)
    print('finished initial reconstruction')

    damaged_uf = UnionFind(damaged)

    for p in damaged:
        for q in (p + d for d in NESW):
            if q in damaged:
                damaged_uf.union(p, q)

    damaged_groups = damaged_uf.as_dict()

    path = Path(get_viable_start(grid))
    path = continue_path(grid, path)

    # The path needs to pass through every non-obstructed tile.
    desired_length = sum(1 for p in grid.rect() if grid[p] != '#')
    i = 0

    for grid, damaged, path in dfs(
        (grid, damaged, path), lambda args: possible_repairs(
            *args, damaged_groups
        )
    ):
        if i % 100 == 0:
            print(f'iteration {i}, pathlen {len(path)}:\n' + grid.picture_with_path(path) + '\n')
        #     input()
        
        # if not damaged:
        #     print(f'leaf node at index {i}')
        #     print(grid.picture_with_path(path))
        
        if not damaged and len(path) == desired_length:
            return grid

        i += 1

    assert False, 'no viable repair found...'

    # idea: in order for a full path to be possible, at every stage, each
    # 'region' of . tiles must have at least two 'entry points' to the path.
    # so if we can keep track of those entry points, we may be able to prune
    # the tree by seeing when those entry points decrease to 1 or 0
    #
    # 


    # let's think about the part of the graph that's outside of the path
    # at the start this is one contiguous region and it must stay a contiguous
    # region all while the path is being constructed (well except for #s)
    # so if we add a square to the path, how can we tell if it splits a region?
    # well, 


    # so at the start, each node on the grid is connected to all its neighbours
    # when a square is added to the path, that breaks all the connections
    # involving that square --- we can quickly do that
    # we can then check for connected components---but won't that be a lot of
    # work?
    # well, we can assume the graph is entirely connected beforehand
    # and if removing this square makes the graph disconnected, then at least
    # one of the 8 squares around it must already be in the path

    #  ...
    #  .#.
    #  ...

def repair_pic(ip: str) -> str:
    grid = parse(ip)
    grid = repair(grid)
    return grid.picture()

def p2(ip: str) -> int:
    grid = parse(ip)
    grid = repair(grid)
    return printing_time(grid)


# whenever we place a trace, we can compute the two ends of the path