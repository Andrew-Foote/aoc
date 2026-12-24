from collections.abc import Callable, Generator, Iterable
from dataclasses import dataclass
import functools as ft
import math
from typing import assert_never, overload, Self

@dataclass(frozen=True, slots=True)
class Vec:
    x: int
    y: int

    def __iter__(self) -> Generator[int]:
        yield self.x
        yield self.y

    def __add__(self, other: 'Vec') -> 'Vec':
        return Vec(self.x + other.x, self.y + other.y)

    def __neg__(self) -> 'Vec':
        return Vec(-self.x, -self.y)

    def __rmul__(self, scalar: int) -> 'Vec':
        return Vec(scalar * self.x, scalar * self.y)

    def __floordiv__(self, scalar: int) -> 'Vec':
        return Vec(self.x // scalar, self.y // scalar)

    def sqnorm(self) -> int:
        return self.x ** 2 + self.y ** 2

    def manhattan(self) -> int:
        return abs(self.x) + abs(self.y)

    def rot_clockwise(self) -> 'Vec':
        return Vec(-self.y, self.x)

    def rot_anticlockwise(self) -> 'Vec':
        return Vec(self.y, -self.x)
    
    def hflip(self) -> 'Vec':
        return Vec(-self.x, self.y)

def dot_prod(u: Vec, v: Vec) -> int:
    return u.x * v.x + u.y * v.x

def orthogonal(u: Vec, v: Vec) -> bool:
    return dot_prod(u, v) == 0

NORTH = Vec(0, -1)
EAST = Vec(1, 0)
SOUTH = Vec(0, 1)
WEST = Vec(-1, 0)
NESW = (NORTH, EAST, SOUTH, WEST)

@dataclass(frozen=True, slots=True, order=True)
class Point:
    x: int
    y: int

    def __iter__(self) -> Generator[int]:
        yield self.x
        yield self.y

    def __getitem__(self, i) -> int:
        return tuple(self)[i]

    def __add__(self, other: Vec) -> 'Point':
        return Point(self.x + other.x, self.y + other.y)

    @overload
    def __sub__(self, other: 'Point') -> 'Vec':
        ...

    @overload
    def __sub__(self, other: 'Vec') -> 'Point':
        ...

    def __sub__(self, other):
        if isinstance(other, Point):
            return Vec(self.x - other.x, self.y - other.y)
        elif isinstance(other, Vec):
            return self + (-other)
        else:
            assert_never()

ORIGIN = Point(0, 0)

def euc_dist(p: Point, q: Point) -> float:
    return math.sqrt((q.x - p.x)**2 + (q.y - p.y)**2)
    
@dataclass(frozen=True, slots=True)
class Rect:
    @classmethod
    def bounding(cls, points: Iterable[Point]) -> Self:
        points_list = list(points)
        xmin = xmax = ymin = ymax = None

        for p in points_list:
            if xmin is None or p.x < xmin:
                xmin = p.x
            if xmax is None or p.x > xmax:
                xmax = p.x
            if ymin is None or p.y < ymin:
                ymin = p.y
            if ymax is None or p.y > ymax:
                ymax = p.y

        assert (
            xmin is not None and xmax is not None 
            and ymin is not None and ymax is not None
        )
        tl = Point(xmin, ymin)
        tr = Point(xmax + 1, ymax + 1)
        return cls(tl, tr)

    tl: Point
    br: Point

    @property
    def left(self) -> int:
        return self.tl.x
     
    @property
    def right(self) -> int:
        return self.br.x
    
    @property
    def top(self) -> int:
        return self.tl.y
    
    @property
    def bottom(self) -> int:
        return self.br.y

    @property
    def tr(self) -> Point:
        return Point(self.right, self.top)

    @property
    def bl(self) -> Point:
        return Point(self.left, self.bottom)
    
    @property
    def width(self) -> int:
        return self.right - self.left
    
    @property
    def height(self) -> int:
        return self.bottom - self.top
    
    def area(self) -> int:
        return self.width * self.height

    def __contains__(self, p: Point) -> bool:
        return self.left <= p.x < self.right and self.top <= p.y < self.bottom

    def includes(self, inner: 'Rect') -> bool:
        return (
            self.top <= inner.top
            and inner.bottom <= self.bottom
            and self.left <= inner.left
            and inner.right <= self.right
        )
    
    def __iter__(self) -> Generator[Point]:
        for y in range(self.top, self.bottom):
            for x in range(self.left, self.right):
                yield Point(x, y)
    
    def picture(self, draw: Callable[[Point], str]) -> str:
        lines: list[str] = []

        for y in range(self.top, self.bottom):
            line_chars: list[str] = []
            
            for x in range(self.left, self.right):
                line_chars.append(draw(Point(x, y)))

            lines.append(''.join(line_chars))

        return '\n'.join(lines)

    def inner_corners(self) -> tuple[Point, Point, Point, Point]:
        return (
            self.tl, 
            self.tr - Vec(1, 0),
            self.br - Vec(1, 1),
            self.bl - Vec(0, 1)
        )

    def top_side(self) -> Generator[Point]:
        for x in range(self.width):
            yield self.tl + x * EAST

    def bottom_side(self) -> Generator[Point]:
        for x in range(self.width):
            yield self.bl + x * EAST

    def left_side(self) -> Generator[Point]:
        for y in range(self.height):
            yield self.tl + y * SOUTH

    def right_side(self) -> Generator[Point]:
        for y in range(self.height):
            yield self.tr + y * SOUTH

    def inner_bottom_side(self) -> Generator[Point]:
        for p in self.bottom_side():
            yield p + NORTH

    def inner_right_side(self) -> Generator[Point]:
        for p in self.right_side():
            yield p + WEST

    def inner_boundary(self) -> Generator[Point]:
        yield from self.top_side()
        yield from self.inner_right_side()
        yield from self.inner_bottom_side()
        yield from self.left_side()

@dataclass(frozen=True, slots=True, eq=False)
class Grid:
    rows: list[list[str]]

    @property
    def width(self) -> int:
        return len(self.rows[0])

    @property
    def height(self) -> int:
        return len(self.rows)

    @property
    def area(self) -> int:
        return self.width * self.height

    def __post_init__(self) -> None:
        if not self.rows:
            raise ValueError('empty grid')
        
        for i, row in enumerate(self.rows[1:], start=1):
            if len(row) != self.width:
                raise ValueError(
                    f'grid row {i} has length {len(row)} but row 0 has '
                    f'length {self.width}'
                )

    @classmethod
    def parse(cls, src: str) -> Self:
        return cls([list(line) for line in src.splitlines()])

    @classmethod
    def from_dims(cls, width: int, height: int, value: str=' ') -> Self:
        return cls([[value for _ in range(width)] for _ in range(height)])

    @ft.cache
    def rect(self) -> Rect:
        return Rect(Point(0, 0), Point(self.width, self.height))

    def picture(self) -> str:
        return self.rect().picture(lambda p: self[p])
    
    def __getitem__(self, p: Point) -> str:
        return self.rows[p.y][p.x]

    def __setitem__(self, p: Point, v: str) -> None:
        self.rows[p.y][p.x] = v
