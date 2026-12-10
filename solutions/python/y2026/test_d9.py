from solutions.python.lib.grid2 import EAST, NORTH, Point, SOUTH, WEST
from solutions.python.y2026.d9 import (
    parse, tile_compatibility, pos_compatibility, possible_traces
)

grid_pic = '''\
F-7#F7
L.....
F..JF.
L..7..
F.....
L-J#LJ\
'''

def test_tile_compatibility() -> None:
    assert tile_compatibility('|', '|', NORTH) == 3
    assert tile_compatibility('|', '|', SOUTH) == 3
    assert tile_compatibility('|', '|', EAST) == 1
    assert tile_compatibility('|', '|', WEST) == 1

    assert tile_compatibility('|', '-', NORTH) == 0
    assert tile_compatibility('|', '-', SOUTH) == 0
    assert tile_compatibility('|', '-', EAST) == 0
    assert tile_compatibility('|', '-', WEST) == 0

    assert tile_compatibility('|', '.', NORTH) == 2
    assert tile_compatibility('|', '.', SOUTH) == 2
    assert tile_compatibility('|', '.', EAST) == 1
    assert tile_compatibility('|', '.', WEST) == 1

    assert tile_compatibility('|', '#', NORTH) == 0
    assert tile_compatibility('|', '#', SOUTH) == 0
    assert tile_compatibility('|', '#', EAST) == 1
    assert tile_compatibility('|', '#', WEST) == 1

    assert tile_compatibility('F', '-', EAST) == 3
    assert tile_compatibility('7', '#', EAST) == 1
    assert tile_compatibility('#', 'F', EAST) == 1
    assert tile_compatibility('-', '.', SOUTH) == 1
    assert tile_compatibility('|', '7', NORTH) == 3
    assert tile_compatibility('.', '|', EAST) == 1
    assert tile_compatibility('-', '7', NORTH) == 0

def test_possible_traces() -> None:
    grid = parse(grid_pic)
    assert set(possible_traces(grid, Point(1, 1))) == {'-', '7'}
    assert set(possible_traces(grid, Point(2, 1))) == {'|', 'J', 'L'}
    assert set(possible_traces(grid, Point(3, 1))) == {'F', '7'}

    grid = parse('\n'.join((
        '...#..',
        '......',
        'F...F.',
        'L..7..',
        '......',
        '...#..'
    )))

    assert set(possible_traces(grid, Point(0, 0))) == {'F'}