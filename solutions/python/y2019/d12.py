test_inputs = [
    ('example1', '''\
<x=-1, y=0, z=2>
<x=2, y=-10, z=-7>
<x=4, y=-8, z=8>
<x=3, y=5, z=-1>

10''', [
        ('p1', 179)    
    ])
]

from collections.abc import Generator
from dataclasses import dataclass
import re
from typing import overload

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

    return total_energy(moon_pos, moon_vel)