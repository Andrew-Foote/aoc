test_inputs = [
    ('example1', '''\
7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3''', [
        ('p1', 6)
    ])
]

from collections import defaultdict
from solutions.python.lib.grid2 import Point

def p1(ip: str) -> int:
    graph: defaultdict[int, set[int]] = defaultdict(set)

    for line in ip.splitlines():
        key, values = line.split('-')
        key_int = int(key)
        value_ints = [int(v) for v in values.split(',')]

        for value_int in value_ints:
            graph[key_int].add(value_int)
            graph[value_int].add(key_int)

    # ok we should be able to find four corners, assuming it's a square shape,
    # which'll be distinguished by having degree 2
    # and the edge nodes will have degree 3
    # all other nodes will have degree 4

    corners = [k for k in graph if len(graph[k]) == 2]
    print(corners)

    grid: dict[Point, int] = {}
    locations: dict[int, Point] = {}

    def add_to_grid(loc: Point, node: int) -> None:
        grid[loc] = node
        assert node not in locations
        locations[node] = loc

    # arbitrarily choose a corner and one of its neighbours as (0, 0) and
    # (0, 10)

    origin = corners[0]
    add_to_grid(Point(0, 0), origin)
    top_edge_start = list(graph[corners[0]])[0]
    add_to_grid(Point(1, 0), top_edge_start)

    # each edge node has degree 3, and of its 3 neighbours, two are either
    # corners (with degree 2) or edge nodes (with degree 3), and one is a
    # middle node (with degree 4); so to go along the edge, we look for nodes
    # with degree < 4 which we haven't already visited

    x = 1

    while True:
        cur = grid[Point(x, 0)]
        nbs = graph[cur]
        deg = len(nbs)

        if deg == 2:
            break

        poss_nxts = [n for n in nbs if n not in locations and len(graph[n]) < 4]
        assert len(poss_nxts) == 1
        nxt = poss_nxts[0]
        x += 1
        add_to_grid(Point(x, 0), nxt)

    width = x + 1

    # now that the top row is done, we can do each subsequent row by looking at
    # previous row and taking the unique unvisited neighbour of each node
    # once we find that there are no unviisted neighbours left we've done the
    # last row

    y = 0
    
    while True:
        no_below_count = 0

        for x in range(width):
            above = grid[Point(x, y)]
            poss_belows = [n for n in graph[above] if n not in locations]

            if poss_belows:
                assert len(poss_belows) == 1
                below = poss_belows[0]
                add_to_grid(Point(x, y + 1), below)
            else:
                no_below_count += 1

        if no_below_count == width:
            break
        elif no_below_count > 0:
            raise Exception(f'no_below_count should be either 0 or {width}')

        y += 1

    height = y + 1

    # now that the grid is done we can find the centre easily

    assert width % 2 == 1
    assert height % 2 == 1
    print(width, height, locations[1], locations[2], locations[3])
    return grid[Point(width // 2, height // 2)]

def construct_grid(
    graph: dict[int, set[int]], origin: int, top_edge_start: int
) -> tuple[int, int, dict[Point, int], dict[int, Point]]:
    
    grid: dict[Point, int] = {}
    locations: dict[int, Point] = {}

    def add_to_grid(loc: Point, node: int) -> None:
        grid[loc] = node
        assert node not in locations
        locations[node] = loc

    # arbitrarily choose a corner and one of its neighbours as (0, 0) and
    # (0, 10)

    add_to_grid(Point(0, 0), origin)
    add_to_grid(Point(1, 0), top_edge_start)

    # each edge node has degree 3, and of its 3 neighbours, two are either
    # corners (with degree 2) or edge nodes (with degree 3), and one is a
    # middle node (with degree 4); so to go along the edge, we look for nodes
    # with degree < 4 which we haven't already visited

    x = 1

    while True:
        cur = grid[Point(x, 0)]
        nbs = graph[cur]
        deg = len(nbs)

        if deg == 2:
            break

        poss_nxts = [n for n in nbs if n not in locations and len(graph[n]) < 4]
        assert len(poss_nxts) == 1
        nxt = poss_nxts[0]
        x += 1
        add_to_grid(Point(x, 0), nxt)

    width = x + 1

    # now that the top row is done, we can do each subsequent row by looking at
    # previous row and taking the unique unvisited neighbour of each node
    # once we find that there are no unviisted neighbours left we've done the
    # last row

    y = 0
    
    while True:
        no_below_count = 0

        for x in range(width):
            above = grid[Point(x, y)]
            poss_belows = [n for n in graph[above] if n not in locations]

            if poss_belows:
                assert len(poss_belows) == 1
                below = poss_belows[0]
                add_to_grid(Point(x, y + 1), below)
            else:
                no_below_count += 1

        if no_below_count == width:
            break
        elif no_below_count > 0:
            raise Exception(f'no_below_count should be either 0 or {width}')

        y += 1

    height = y + 1
    return width, height, grid, locations

def p2(ip: str) -> str:
    graph: defaultdict[int, set[int]] = defaultdict(set)

    for line in ip.splitlines():
        key, values = line.split('-')
        key_int = int(key)
        value_ints = [int(v) for v in values.split(',')]

        for value_int in value_ints:
            graph[key_int].add(value_int)
            graph[value_int].add(key_int)

    # ok we should be able to find four corners, assuming it's a square shape,
    # which'll be distinguished by having degree 2
    # and the edge nodes will have degree 3
    # all other nodes will have degree 4

    corners = [k for k in graph if len(graph[k]) == 2]

    for corner in corners:
        for top_edge_start in graph[corner]:
            width, height, grid, locations = construct_grid(
                graph, corner, top_edge_start
            )

            locs123 = (locations[1], locations[2], locations[3])
            print(locs123)
            desired = (Point(47, 30), Point(29, 59), Point(56, 35))
            
            diffs = (
                locs123[0] - desired[0], 
                locs123[1] - desired[1], 
                locs123[2] - desired[2]
            )

            print(diffs)

            if len(set(diffs)) == 1:
                offset = diffs[0]
                print(locations[2026])
                p = locations[2026] - offset
                return f'{p.x},{p.y}'
