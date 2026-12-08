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
from dataclasses import dataclass
import re
import numpy as np

@dataclass
class IsAt:
    name: str
    location: int

@dataclass
class IsAtFrom:
    lname: str
    offset: int
    rname: str

@dataclass
class IsBetween:
    lname: str
    rname1: str
    rname2: str

Clause = IsAt | IsAtFrom | IsBetween

def get_unknowns(clause: Clause) -> Generator[str]:
    match clause:
        case IsAt(name, _):
            yield name
        case IsAtFrom(lname, _, rname):
            yield from (lname, rname)
        case IsBetween(lname, rname1, rname2):
            yield from (lname, rname1, rname2)

IS_AT_PAT = r'(\w+) is at ([+-]?\d+),([+-]?\d+)'
IS_AT_FROM_PAT = r'(\w+) is ([+-]?\d+),([+-]?\d+) from (\w+)'
IS_BETWEEN_PAT = r'(\w+) is between (\w+) and (\w+)'

def parse(ip: str) -> tuple[list[Clause], list[Clause]]:
    x_clauses: list[Clause] = []
    y_clauses: list[Clause] = []

    for line in ip.splitlines():
        if (m := re.match(IS_AT_PAT, line)) is not None:
            v, x, y = m.groups()
            x_clauses.append(IsAt(v, int(x)))
            y_clauses.append(IsAt(v, int(y)))
        elif (m := re.match(IS_AT_FROM_PAT, line)) is not None:
            v, x, y, u = m.groups()
            x_clauses.append(IsAtFrom(v, int(x), u))
            y_clauses.append(IsAtFrom(v, int(y), u))
        elif (m := re.match(IS_BETWEEN_PAT, line)) is not None:
            v, u1, u2 = m.groups()
            x_clauses.append(IsBetween(v, u1, u2))
            y_clauses.append(IsBetween(v, u1, u2))
        else:
            raise Exception(f'unparsable line: {line}')

    return x_clauses, y_clauses

def solve(clauses: list[Clause], target: str) -> int:
    unknowns = list(set().union(*(get_unknowns(clause) for clause in clauses)))

    lhs_rows: list[list[int]] = []
    rhs_entries: list[int] = []

    for clause in clauses:
        match clause:
            case IsAt(x, a):
                # x = a
                lhs = [int(x == y) for y in unknowns]
                rhs = a
            case IsAtFrom(x, a, y):
                # x = y + a
                # i.e. x - y = a
                lhs = [(1 if z == x else -1 if z == y else 0) for z in unknowns]
                rhs = a
            case IsBetween(x, y1, y2):
                # x = (y1 + y2)/2
                # i.e. 2x - y1 - y2 = 0
                lhs = [
                    (2 if z == x else -1 if z in (y1, y2) else 0)
                    for z in unknowns
                ]

                rhs = 0

        lhs_rows.append(lhs)
        rhs_entries.append(rhs)

    lhs_matrix = np.array(lhs_rows)
    rhs_vector = np.array(rhs_entries)
    lhs_inv = np.linalg.pinv(lhs_matrix)
    solution = lhs_inv @ rhs_vector
    target_index = unknowns.index(target)
    return round(solution[target_index])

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