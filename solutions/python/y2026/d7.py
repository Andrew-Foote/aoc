test_inputs = [
    ('example1', '''\
A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B''', [
        ('p1', '10185,13797')
    ])
]

from collections.abc import Generator
from collections import defaultdict
from dataclasses import dataclass
import operator
import re
from typing import assert_never, Self
import functools as ft
from fractions import Fraction
import numpy as np
from solutions.python.lib.grid2 import ORIGIN, Point, Vec

def midpoint(p1: Point, p2: Point) -> Point:
    return ORIGIN + ((p1 - ORIGIN) + (p2 - ORIGIN)) // 2

@dataclass
class AffComb:
    const_coeff: Fraction
    var_coeffs: dict[str, Fraction]

    def __post_init__(self) -> None:
        to_del: list[str] = [
            x for x, a in self.var_coeffs.items() if a == Fraction(0)
        ]

        for x in to_del:
            del self.var_coeffs[x]

    def __getitem__(self, x: str) -> Fraction:
        return self.var_coeffs.get(x, Fraction(0))

    def vars(self) -> Generator[str]:
        yield from self.var_coeffs.keys()

    def __add__(self, other: Self) -> Self:
        return self.__class__(
            self.const_coeff + other.const_coeff,
            {x: self[x] + other[x] for x in {*self.vars(), *other.vars()}}
        )

    def __rmul__(self, other: int | Fraction) -> Self:
        a = Fraction(other)
        
        return self.__class__(
            a * self.const_coeff, 
            {x: a * self[x] for x in self.vars()}
        )

    def __neg__(self) -> Self:
        return (-1) * self

    def __sub__(self, other: Self) -> Self:
        return self + (-other)

    def __truediv__(self, other: int | Fraction) -> Self:
        return (Fraction(1) / other) * self

    def subst(self, x: str, t: Self) -> 'AffComb':
        return ft.reduce(
            operator.add,
            (self[y] * (t if y == x else var(y)) for y in self.vars()),
            const(self.const_coeff),
        )

    def rhs_for_subject(self, subject: str) -> 'AffComb':
        a = self[subject]

        if not a:
            raise ValueError(
                f'{subject} does not appear in the equation {self} = 0'
            )

        return var(subject) - self / a

    def __str__(self) -> str:
        first = True
        parts: list[str] = []

        for x in self.vars():
            a = self[x]
            mag = '' if abs(a) == Fraction(1) else str(abs(a))

            if first:
                sgn = '-' if a < 0 else ''
                parts.append(f'{sgn}{mag}{x}')
            elif a < 0:
                parts.append(f' - {mag}{x}')
            elif a > 0:
                parts.append(f' + {mag}{x}')

            first = False

        b = self.const_coeff

        if first:
            parts.append(str(b))
        elif b > 0:
            parts.append(f' + {b}')
        elif b < 0:
            parts.append(f' - {-b}')

        return ''.join(parts)

def var(name: str) -> AffComb:
    return AffComb(Fraction(0), {name: Fraction(1)})

def const(value: int | Fraction) -> AffComb:
    return AffComb(Fraction(value), {})

# An equation can be represented by the LHS it has if it's rearranged so that
# its RHS is 0.
def eqn(lhs: AffComb, rhs: AffComb) -> AffComb:
    return lhs - rhs

def solve(eqns: list[AffComb], target: str) -> int:
    xs = sorted(set().union(*(eqn.vars() for eqn in eqns)))
    n = len(xs)
    index_map: dict[str, int] = {x: i for i, x in enumerate(xs)}

    A_rows: list[list[Fraction]] = []
    b_entries: list[Fraction] = []

    for eqn in eqns:
        A_rows.append([eqn[xs[j]] for j in range(n)])
        b_entries.append(-eqn.const_coeff)

    # to solve Ax = b, if A was square, we'd find the inverse A^-1, then
    # x = A^-1 Ax = A^-1 b
    # 

    A = np.array(A_rows).astype(float)
    print(A.shape)
    # m = number of rows = number of eqns
    # n = number of columns = number of variables
    # if there are less eqns than variables there will definitely be many
    # solutions
    # so we expect m < n to be false, i.e. m >= n
    print(A)
    Ainv = np.linalg.pinv(A)
    b = np.array(b_entries)
    s = Ainv @ b
    return int(s[index_map[target]])

IS_AT_PAT = r'(\w+) is at ([+-]?\d+),([+-]?\d+)'
IS_AT_FROM_PAT = r'(\w+) is ([+-]?\d+),([+-]?\d+) from (\w+)'
IS_BETWEEN_PAT = r'(\w+) is between (\w+) and (\w+)'

def parse(ip: str) -> tuple[list[AffComb], list[AffComb]]:
    x_eqns: list[AffComb] = []
    y_eqns: list[AffComb] = []

    for line in ip.splitlines():
        if (m := re.match(IS_AT_PAT, line)) is not None:
            name, x, y = m.groups()
            x_eqns.append(eqn(var(name), const(int(x))))
            y_eqns.append(eqn(var(name), const(int(y))))
        elif (m := re.match(IS_AT_FROM_PAT, line)) is not None:
            lname, x, y, rname = m.groups()
            x_eqns.append(eqn(var(lname), var(rname) + const(int(x))))
            y_eqns.append(eqn(var(lname), var(rname) + const(int(y))))
        elif (m := re.match(IS_BETWEEN_PAT, line)) is not None:
            lname, rname1, rname2 = m.groups()
            x_eqns.append(eqn(var(lname), (var(rname1) + var(rname2)) / 2))
            y_eqns.append(eqn(var(lname), (var(rname1) + var(rname2)) / 2))
        else:
            raise Exception(f'unparsable line: {line}')

    return x_eqns, y_eqns

def p1(ip: str) -> str:
    x, y = parse(ip)
    sx = solve(x, 'SHOVEL')
    sy = solve(y, 'SHOVEL')
    return f'{sx},{sy}'

def p2(ip: str) -> str:
    x, y = parse(ip)
    sx = solve(x, 'X')
    sy = solve(y, 'X')
    return f'{sx},{sy}'