test_inputs = [
    ('example1', '''\
Room "T":

92tt9
2929t
TTt2T
ttt29
99t9t

##.##
##..#
..#..
#...#
##.##


Room "t":

t9tt9
9t2tt
t9t9t
tt22t
9tt29

##.##
##..#
..#..
#..##
##.##


Room "9":

92229
ttt9t
t2ttt
t9t29
9tt9t

##.##
###.#
..#..
#.###
##.##


Room "2":

92299
222t2
222t2
9t222
29229

##.##
#..##
..#..
##..#
##.##''', [
        ('p1', 19472200)
    ])
]

from dataclasses import dataclass
import re
from solutions.python.lib.grid2 import Grid, NESW, Point

@dataclass
class Room:
    name: str
    recursive_grid: Grid
    mundane_grid: Grid

    # for each side, we need to know the available doorways, and what the
    # shortest path is to each other doorway

    #  ##.###
    #  ##.###
    #  ......
    #  ##.###

    # we could have a situation like this where once you've gone from the top
    # doorway to the bottom one, you can't go between the left and right
    # doorways. how do we handle that?
    #
    # 
    #
    # 

    #  #.###.#
    #  ..###.#
    #  #.....#
    #  #######
    

    def doorways(self) -> set[Point]:
        return {
            p for p in self.mundane_grid.rect().inner_boundary() 
            if self.mundane_grid[p] == '.'
        }

    def weights(self) -> dict[tuple[Point, Point], int]:
        result: dict[tuple[Point, Point], int] = {}
        doorways = list(self.doorways)

        for i, d1 in enumerate(doorways):
            for d2 in doorways[i + 1:]:
                result[d1, d2] = shortest_path_length(self.mundane_grid, d1, d2)

        return result

def shortest_path_length(grid: Grid, start: Point, end: Point) -> int:
    visited: set[Point] = {start}
    edge: set[Point] = {start}
    length = 0

    while end not in edge:
        length += 1
        new_edge: set[Point] = set()

        for cur in edge:
            for nxt in (cur + dir_ for dir_ in NESW):
                if nxt not in visited and grid[nxt] == '.':
                    new_edge.add(nxt)
                    visited.add(nxt)

        if not new_edge:
            raise ValueError(f'no path from {start} to {end}')

        edge = new_edge

    return length

def parse(ip: str) -> list[Room]:
    rooms: list[Room] = []
    room_ips = ip.split('\n\n\n')

    for room_ip in room_ips:
        name_ip, recursive, mundane = room_ip.split('\n\n')

        if (m := re.match('Room "(\w+)"', name_ip)) is None:
            assert False, name_ip
        else:
            name, = m.groups()
            room = Room(name, Grid(recursive), Grid(mundane))
            rooms.append(room)

    return rooms
        
def p1(ip: str) -> int:
    # we need the fewest steps required to get from the leftmost column to the
    # rightmost column (start and end points can be any cell within their
    # columns)
    # we have to expand the rooms 8 times, then deploy each room in mundane mode
    # so for a given room in mundane mode, we can work out the shortest distance
    # between each pair of openings on the border (also need the sides the
    # enter and exit are on)

    # for each combination of sides we can work out the shortest distance
    # required to transition between them
    # 
    # then, for a room in recursive mode, we can work out transition
    return 0