test_inputs = [
    ('example1', '''\
<x=-1, y=0, z=2>
<x=2, y=-10, z=-7>
<x=4, y=-8, z=8>
<x=3, y=5, z=-1>

10''', [
        ('p1', 179),
    ]),
    ('example2', '''\
<x=-8, y=-10, z=0>
<x=5, y=5, z=10>
<x=2, y=-7, z=3>
<x=9, y=-8, z=-3>

100''', [
        ('p1', 1940)
    ])
]

from collections.abc import Generator
from dataclasses import dataclass
import math
import re
from typing import overload
from solutions.python.lib.utils import cycle_info_floyd

@dataclass
class Point:
    x: int
    y: int
    z: int

    def __getitem__(self, i: int) -> int:
        return getattr(self, 'xyz'[i])

    def __setitem__(self, i: int, v: int) -> None:
        setattr(self, 'xyz'[i], v)

    def __add__(self, other: 'Vec') -> 'Point':
        return Point(self.x + other.x, self.y + other.y, self.z + other.z)

    @overload
    def __sub__(self, other: 'Vec') -> 'Point':
        ...

    @overload
    def __sub__(self, other: 'Point') -> 'Vec':
        ...
    
    def __sub__(self, other):
        cls = Vec if isinstance(other, Point) else Point
        return cls(self.x - other.x, self.y - other.y, self.z - other.z)

ORIGIN = Point(0, 0, 0)

@dataclass
class Vec:
    x: int
    y: int
    z: int

    def __getitem__(self, i: int) -> int:
        return getattr(self, 'xyz'[i])

    def __setitem__(self, i: int, v: int) -> None:
        setattr(self, 'xyz'[i], v)

def parse(ip: str) -> tuple[list[Point], int]:
    parts = ip.split('\n\n')
    assert len(parts) in (1, 2)
    positions_part = parts[0]
    step_count = int(parts[1]) if len(parts) == 2 else 1000

    positions: list[Point] = []

    for line in positions_part.splitlines():
        m = re.match(r'<x=(-?\d+), y=(-?\d+), z=(-?\d+)>', line)

        if m is None:
            raise ValueError(f'unparsable line: {line}')

        x, y, z = m.groups()
        positions.append(Point(int(x), int(y), int(z)))

    return positions, step_count

def step(moon_pos: list[Point], moon_vel: list[Vec]) -> None:
    moon_count = len(moon_pos)

    for i in range(moon_count):
        for j in range(moon_count):
            for k in range(3):
                if moon_pos[i][k] < moon_pos[j][k]:
                    moon_vel[i][k] += 1
                    moon_vel[j][k] -= 1

    for i in range(moon_count):
        moon_pos[i] += moon_vel[i]

# The state of an individual set of coordinates. There will be 3 states, one for
# the x-coordinate, one for the y-coordinate, one for the z-coordinate.
@dataclass(slots=True)
class State:
    pos: list[int]
    vel: list[int]

    def next(self) -> 'State':
        pos = self.pos
        vel = self.vel
        new_pos: list[int] = pos.copy()
        new_vel: list[int] = vel.copy()
        n = len(pos)

        for i in range(n):
            for j in range(n):
                if pos[i] < pos[j]:
                    new_vel[i] += 1
                    new_vel[j] -= 1

        for i in range(n):
            new_pos[i] += new_vel[i]

        return State(new_pos, new_vel)

    def cycle_info(self) -> tuple[int, int]:
        return cycle_info_floyd(self, lambda self: self.next())

def p1_norm(v: Vec) -> int:
    return abs(v.x) + abs(v.y) + abs(v.z)

def total_energy(moon_pos: list[Point], moon_vel: list[Vec]) -> int:
    return sum(
        p1_norm(pos - ORIGIN) * p1_norm(vel)
        for pos, vel in zip(moon_pos, moon_vel)
    )

def p1(ip: str) -> int:
    # need to calculate total energy of system after simulating for 1000 steps
    # this is the sum of the total energy of each individual moon
    # for 1 moon, total energy = potential energy * kinetic energy
    # potential energy = sum of abs values of position coordinates
    # kinetic energy = sum of abs values velocity coordinates

    moon_pos, step_count = parse(ip)
    moon_vel = [Vec(0, 0, 0) for _ in moon_pos]
    print(f'initial state', moon_pos, moon_vel)

    for i in range(step_count):
        step(moon_pos, moon_vel)
        print(f'after {i + 1} steps', moon_pos, moon_vel)
        print(f'energy={total_energy(moon_pos, moon_vel)}')

    return total_energy(moon_pos, moon_vel)

def p2(ip: str) -> int:
    # need to find number of steps it takes for the state to repeat
    # the state consists of the moons' positions and velocities
    # so, for each moon we have six scalar variables: px, py, pz, vx, vy, vz
    # on each step we have:
    # vx_new = vx + [num of moons at gr x-pos] - [num of moons at lr x-pos]
    #  ...
    # px_new  = px + vx_new

    # hmm... when the state repeats, the total energy will be the same as before
    # does that help at all?
    # also the initial state has all velocities 0, that means if it's the
    # initial state that repeats, energy will be all potential
    # but not sure how that helps#

    # what if we consider an individual moon?
    # well, with no gravity from other moons to change its velocity, it remains
    # stationary

    # what about each coordinate? each coordinate is basically changing
    # independently - vx_new and px_new for a given moon depend only on the
    # px of all moons, and the vx of this moon
    # so we can see when each set of coordinates repeats, and then go from there

    moon_pos, step_count = parse(ip)
    moon_vel = [Vec(0, 0, 0) for _ in moon_pos]

    x = State([pos.x for pos in moon_pos], [vel.x for vel in moon_vel])
    y = State([pos.y for pos in moon_pos], [vel.y for vel in moon_vel])
    z = State([pos.z for pos in moon_pos], [vel.z for vel in moon_vel])

    xs, xl = x.cycle_info()
    ys, yl = y.cycle_info()
    zs, zl = z.cycle_info()

    s = max(xs, ys, zs)
    l = math.lcm(xl, yl, zl)
    return s + l