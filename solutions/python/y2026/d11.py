test_inputs = [(
    'example1', '''\
acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359''', [
        ('p1', 3545),
        ('inputs_csv', '412, 415, 416, 421, 422, 423, 424, 429, 430, 433, 438, 441, 442, 447, 448, 449, 450, 455, 456, 459, 460, 463, 464, 469, 470, 471, 472, 477, 478, 481, 486, 489, 490, 495, 496, 497, 498, 503, 504, 507'),
        ('p2', 40)
    ] 
)]

from collections.abc import Generator, Iterable
from dataclasses import dataclass
from enum import Enum
import functools as ft
import math
import re
from typing import assert_never, Literal, Self

# A wrapper around math.inf and -math.inf to allow them to be used as
# typing.Literal values.
@ft.total_ordering
class Inf(Enum):
    POS = math.inf
    NEG = -math.inf

    def __lt__(self, other) -> bool:
        if isinstance(other, self.__class__):
            return self.value < other.value

        return self.value < other

    def __str__(self) -> str:
        match self:
            case self.POS:
                return 'oo'
            case self.NEG:
                return '-oo'
            case _:
                assert False

    def __neg__(self) -> Self:
        return self.__class__(-self.value)

    def __add__(self, other: Self | int) -> Self:
        if isinstance(other, self.__class__) and self != other:
            raise ValueError('sum of distinct infinities is undefined')

        return self

    def __radd__(self, other: Self | int) -> Self:
        return self + other
    
    def __sub__(self, other: Self | int) -> Self:
        return self + (-other)

    def __rsub__(self, other: Self | int) -> Self:
        return other + (-self)

type ExtInt = int | Inf

@dataclass(frozen=True)
class Expr:
    """A polynomial of degree 1 whose leading coefficient is either 1 or -1."""

    sign: Literal[1] | Literal[-1]
    const: int

    @classmethod
    def id(cls) -> Self:
        return cls(1, 0)

    def __call__(self, x: int) -> int:
        return self.sign * x + self.const

    def inverse(self) -> Self:
        # if y = ax + b
        # then x = y/a - b/a
        # which is equivalent to x = ay - ab since a is a sign
        return self.__class__(self.sign, -self.sign * self.const)

    def image_of_range(self, i: 'Interval') -> 'Interval':
        if isinstance(i.lb, Inf) or isinstance(i.ub, Inf):
            raise ValueError('interval is unbounded')

        # The function is increasing if the sign is 1, decreasing if the sign is
        # -1.
        match self.sign:
            case 1:
                return Interval(self(i.lb), self(i.ub))
            case -1:
                return Interval(self(i.ub), self(i.lb))
            case _:
                assert_never(self.sign)

    def preimage_of_range(self, i: 'Interval') -> 'Interval':
        return self.inverse().image_of_range(i)

    def __repr__(self) -> str:
        if self.sign == 1:
            if self.const == 0:
                s = 'x'
            else:
                s = f'x + {self.const}'
        else:
            if self.const == 0:
                s = '-x'
            else:
                s = f'{self.const} - x'

        return f'({s})'

def compose_exprs(e1: Expr, e2: Expr) -> Expr:
    # if g(x) = ax + b and f(x) = cx + d
    # then g(f(x)) = a(cx + d) + b = acx + ad + b
    sign: Literal[1, -1] = 1 if e1.sign == e2.sign else -1
    return Expr(sign, e1.sign * e2.const + e1.const)

@dataclass(frozen=True, order=True)
class Interval:
    """A closed interval in the integers. Infinities are allowed as 
    endpoints."""

    lb: ExtInt
    ub: ExtInt

    def size(self) -> int | Inf:
        return self.ub + 1 - self.lb

    def __repr__(self) -> str:
        return f'({self.lb}, {self.ub})'

    def __bool__(self) -> bool:
        return self.lb <= self.ub

    @classmethod
    def empty(cls) -> Self:
        return cls(Inf.POS, Inf.NEG)

    @classmethod
    def full(cls) -> Self:
        return cls(Inf.NEG, Inf.POS)

    def __contains__(self, x: int) -> bool:
        return self.lb <= x <= self.ub

    def __and__(self, other: Self) -> Self:
        return self.__class__(max(self.lb, other.lb), min(self.ub, other.ub))

# partition points are endpoints, e.g.
# [3, 7, 10] -> (-oo, 3], [4, 7], [8, 10], [11, oo)
def intervals_from_partition(partition: list[int]) -> Generator[Interval]:
    lb: ExtInt = Inf.NEG

    for ub in partition:
        yield Interval(lb, ub)
        lb = ub + 1

    yield Interval(lb, Inf.POS)

def unify_intervals(*intervals: Interval) -> Generator[Interval]:
    if not intervals:
        raise ValueError('no intervals to unify')

    fst_interval, *rst_intervals = sorted(intervals)
    lb = fst_interval.lb
    ub = fst_interval.ub

    for interval in rst_intervals:
        if interval.lb == ub + 1:
            ub = interval.ub
        elif interval.lb > ub + 1:
            yield Interval(lb, ub)
            lb = interval.lb
            ub = interval.ub

    yield Interval(lb, ub)
        
@dataclass
class Instruction:
    pieces: dict[Interval, Expr]

    # def __post_init__(self) -> None:
    #     self.pieces = dict([
    #         (i, e) for i, e in self.pieces.items() 
    #         if e.inverse()(2026) in i
    #     ])

    @classmethod
    def id(cls) -> Self:
        return cls({Interval.full(): Expr.id()})
    
    def __call__(self, arg: int) -> int:
        for interval, expr in sorted(self.pieces.items()):
            if arg in interval:
                return expr(arg)

        assert False, 'the pieces should cover the integers'

    def preimage(self, y: int) -> Generator[int]:
        for interval, expr in self.pieces.items():
            x = expr.inverse()(y)

            if x in interval:
                yield x

    def preimage_of_range(self, ys: Interval) -> Generator[Interval]:
        for interval, expr in self.pieces.items():
            xs = expr.preimage_of_range(ys)
            xs &= interval

            if xs:
                yield xs

    # def inverse(self) -> Self:
    #     pieces: dict[Interval, Expr] = {}

    #     for i, e in self.pieces.items():
    #         match e.sign:
    #             case 1:
    #                 i1 = Interval(i.lb + e.const, i.ub + e.const)
    #             case -1:
    #                 i1 = Interval(e.const - i.ub, e.const - i.lb)
    #             case s:
    #                 assert_never(s)

    #         if i1:
    #             pieces[i1] = e.inverse()

    #     return self.__class__(pieces)

def compose_2_instructions(ins1: Instruction, ins2: Instruction) -> Instruction:
    pieces: dict[Interval, Expr] = {}

    # If f(x) = x + a for x in [A, B] and g(y) = by + c for y in [C, D], then
    # for x in [A, B] nn [C - a, D - a], we have f(x) = x + a in [C, D] and
    # hence g(y) = b(x + a) + c.
    # 
    # If f(x) = a - x for x in [A, B] and g(y) = by + c for y in [C, D], then
    # for x in [A, B] nn [a - D, a - C], we have f(x) = a - x in [C, D] and
    # hence g(y) = b(a - x) + c.

    for i1, e1 in ins1.pieces.items():
        for i2, e2 in ins2.pieces.items():
            match e2.sign:
                case 1:
                    i1_adj = Interval(i1.lb - e2.const, i1.ub - e2.const)
                case -1:
                    i1_adj = Interval(e2.const - i1.ub, e2.const - i1.lb)
                case _:
                    assert_never(e2.sign)

            interval = i1_adj & i2

            if interval:
                pieces[interval] = compose_exprs(e1, e2)

    return Instruction(pieces)

def compose_instructions(*instructions: Instruction) -> Instruction:
    result = Instruction.id()

    for i, ins in enumerate(instructions):
        result = compose_2_instructions(ins, result)

    return result

POS_PAT = re.compile(r'acc = acc \+ (-?\d+)(?: if acc ([<>]) (-?\d+))?')
NEG_PAT = re.compile(r'acc = (-?\d+) - acc(?: if acc ([<>]) (-?\d+))?')

def parse(ip: str) -> Generator[Instruction]:
    for line in ip.splitlines():
        m = None
        sign: Literal[1, -1]

        if (m := POS_PAT.match(line)) is not None:
            sign = 1
        elif (m := NEG_PAT.match(line)) is not None:
            sign = -1

        assert m is not None, line
        
        a, op, b = m.groups()
        expr = Expr(sign, int(a))

        if op is None:
            yield Instruction({Interval.full(): expr})
            continue

        assert b is not None
        bound = int(b)
        id_expr = Expr.id()

        match op:
            case '<':
                yield Instruction({
                    Interval(Inf.NEG, bound - 1): expr,
                    Interval(bound, Inf.POS): id_expr
                })
            case '>':
                yield Instruction({
                    Interval(Inf.NEG, bound): id_expr,
                    Interval(bound + 1, Inf.POS): expr
                })
            case _:
                assert False

def p1(ip: str) -> int:
    ins = compose_instructions(*parse(ip))
    return ins(2026)

def inputs_csv(ip: str) -> str:
    ins = compose_instructions(*parse(ip))
    return ', '.join(str(x) for x in sorted(ins.preimage(2026)))

def p2(ip: str) -> int:
    instructions = list(parse(ip))

    sols = {Interval(2026, 2026)}

    for i, ins in enumerate(reversed(instructions)):
        sols = set().union(*map(ins.preimage_of_range, sols))
        sols = set(unify_intervals(*sols))

    return sum(sol.size() for sol in sols)

        # ins = compose_instructions(*reversed(iset))
        # print(len(ins.pieces))
        # sols = set().union(*(ins.preimage(s) for s in sols))
        # print(sorted(sols))
        # print(len(sols), len(range(min(sols), max(sols) + 1)))
        # input()

    return 0

    # we have 84 branches
    # and 153 instructions
    # 153 = 3 * 51 = 3^2 * 17
    # let's divide the structions into 3 groups of 51


    while True:
        x = int(input('x = '))

        for ins in instructions:
            x = ins(x)

        print(f'y = {x}')

    # this doesn't work
    # n = sum(1 for i in instructions if len(i.pieces) == 2)
    # return 2 ** (n - 1)

    sols = {2026}
    nsols = 1

    for ins in reversed(instructions):
        print('::', len(sols), '::', len(ins.pieces), '::', ins)
        input()
        sols = set().union(*(ins.preimage(s) for s in sols))

    return len(sols)



    # observations from testing the behaviour:
    # for many inputs, e.g. 0, 1, 100, 1000, 1,000,000,000 (but not 
    # 10,000,000,000) the output is just 2202992554 + input
    # therefore x = -2202990528 gives 2026
    # x = 22029905229 seems to be a solution too