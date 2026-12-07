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

from collections import defaultdict
from dataclasses import dataclass
import re
from typing import assert_never
from solutions.python.lib.grid2 import ORIGIN, Point, Vec

@dataclass
class IsAt:
    name: str
    location: Point

# this is basically saying lname = rname + offset
@dataclass
class IsAtFrom:
    lname: str
    offset: Vec
    rname: str

# this is basically saying lname = (rname1 + rname2)/2
@dataclass
class IsBetween:
    lname: str
    rname1: str
    rname2: str

Clause = IsAt | IsAtFrom | IsBetween

def get_lname(clause: Clause) -> str:
    match clause:
        case IsAt(lname, _):
            return lname
        case IsAtFrom(lname, _, _):
            return lname
        case IsBetween(lname, _, _):
            return lname
        case _:
            assert_never()

def quality(clause: Clause) -> int:
    match clause:
        case IsAt():
            return 1
        case IsAtFrom():
            return 2
        case IsBetween():
            return 3
        case _:
            assert_never()

IS_AT_PAT = r'(\w+) is at ([+-]?\d+),([+-]?\d+)'
IS_AT_FROM_PAT = r'(\w+) is ([+-]?\d+),([+-]?\d+) from (\w+)'
IS_BETWEEN_PAT = r'(\w+) is between (\w+) and (\w+)'

def parse(ip: str) -> list[Clause]:
    clauses: list[Clause] = []

    for line in ip.splitlines():
        if (m := re.match(IS_AT_PAT, line)) is not None:
            name, x, y = m.groups()
            clauses.append(IsAt(name, Point(int(x), int(y))))
        elif (m := re.match(IS_AT_FROM_PAT, line)) is not None:
            lname, x, y, rname = m.groups()
            clauses.append(IsAtFrom(lname, Vec(int(x), int(y)), rname))
        elif (m := re.match(IS_BETWEEN_PAT, line)) is not None:
            lname, rname1, rname2 = m.groups()
            clauses.append(IsBetween(lname, rname1, rname2))
        else:
            raise Exception(f'unparsable line: {line}')

    return clauses

def solve(clauses: list[Clause]) -> Point:
    keyed_by_lname: defaultdict[str, list[Clause]] = defaultdict(list)

    for clause in clauses:
        lname = get_lname(clause)
        keyed_by_lname[lname].append(clause)

    def get_value(name: str) -> Point:
        clauses = keyed_by_lname[name]
        clauses.sort(key=quality)
        clause = clauses[0]

        match clause:
            case IsAt(_, loc):
                return loc
            case IsAtFrom(_, offset, rname):
                return get_value(rname) + offset
            case IsBetween(_, rname1, rname2):
                return ORIGIN + (
                    (get_value(rname1) - ORIGIN)
                    + (get_value(rname2) - ORIGIN)
                ) // 2

    return get_value('SHOVEL')

def p1(ip: str) -> str:
    sol = solve(parse(ip))
    return f'{sol.x},{sol.y}'