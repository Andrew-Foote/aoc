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
        # ('p1', 3545),
        # ('inputs_csv', '412, 415, 416, 421, 422, 423, 424, 429, 430, 433, 438, 441, 442, 447, 448, 449, 450, 455, 456, 459, 460, 463, 464, 469, 470, 471, 472, 477, 478, 481, 486, 489, 490, 495, 496, 497, 498, 503, 504, 507'),
        # ('p2', 40)
    ] 
)]

from collections.abc import Generator, Iterable
from dataclasses import dataclass
from enum import Enum
import functools as ft
import re
from typing import assert_never, Literal, Self

@dataclass
class Expr:
    sign: Literal[-1] | Literal[1]
    const: int

    def __apply__(self, x: int) -> int:
        return self.sign * x + self.const

def compose_exprs(e1: Expr, e2: Expr) -> Expr:
    # if f(x) = ax + b
    # and g(x) = cx + d
    # then g(f(x)) = c(ax + b) + d = acx + bc + d
    return Expr(e1.sign * e2.sign, e2.sign * e1.const + e2.const)

@dataclass
class Interval:
    lb: int | None
    ub: int | None

    def __contains__(self, x: int) -> bool:
        return (
            (self.lb is None or self.lb <= x) 
            and (self.ub is None or self.ub >= x)
        )

    def __invert__(self) -> Self:
        match (self.lb, self.ub):
            case (None, None):
                return self.__class__(0, 0)
            case (None, _):
                # (-oo, a]' = [a + 1, oo]
                return self.__class__(self.ub + 1, None)
            case (_, None):
                # [a, oo)' = (-oo, a - 1]
                return self.__class__(None, self.lb - 1)
            case _:
                raise ValueError(f'only unbounded intervals can be inverted')

    def __or__(self, other: Self) -> Self:
        lb: int | None
        ub: int | None

        match (self.lb, other.lb):
            case (None, None):
                lb = None
            case (None, a) | (a, None):
                lb = a
            case (a, b):
                lb = max(a, b)

        match (self.ub, other.ub):
            case (None, None):
                ub = None
            case (None, a) | (a, None):
                ub = a
            case (a, b):
                ub = min(a, b)

        return self.__class__(lb, ub)

ADD_PAT = re.compile(r'acc = acc \+ (-?\d+)(?: if acc ([<>]) (-?\d+))?')
SUB_PAT = re.compile(r'acc = (-?\d+) - acc(?: if acc ([<>]) (-?\d+))?')

# say f(x) = x + a and g(x) = x + b
# then g(f(x)) = x + a + b
# say f(x) = x + a and g(x) = b - x
# then g(f(x)) = b - (x + a) = -x - a + b
# say f(x) = a - x and g(x) = x + b
# then g(f(x)) = a - x + b = -x + a + b
# say f(x) = a - x and g(x) = b - x
# then g(f(x)) = b - (a - x) = x - a + b
# so composing these functions will always give you a function of the form x + c
# or c - x
# so a generalized composition will look like a map from ranges (possibly with
# infinite endpoints) to (sign, constant) pairs?

# # f(x) = x + a if x > b else x
#     = x on [-oo, b]
#     = x + a on [b + 1, oo]
# # g(x) = x + a' if x > b' else x
#     = x on [-oo, b']
#     = x + a' on [b' + 1, oo]
# # g(f(x)) = (x + a + a' if x + a > b' else x + a) if x > b else x + a' if x > b' else x
#     = x on [-oo, b]
#     = x + a on [b + 1, oo]

# we have a set of 'pieces' for each instruction
# the basic instruictions' pieces are intervals in ZZ bounded on one side
# intersecting two of these can produce a fully bounded interval
# 

@dataclass(frozen=True)
class Instruction:
    pieces: dict[Interval, Expr]

def compose_instructions(ins1: Instruction, ins2: Instruction) -> Instruction]
    pieces: dict[Interval, Expr]

    for i1, e1 in ins1.pieces.items():
        for i2, e2 in ins2.pieces.items():
            pieces.append(i1 & i2, compose_exprs(e1, e2))

    return Instruction(pieces)

@dataclass(frozen=True)
class Instruction:
    func: Func
    const: int
    cond: Condition | None

    def apply(self, x: int) -> int:
        if self.cond is None or self.cond.eval(x):
            return self.func.apply(x, self.const)

        return x

    def unapply(self, y: int) -> list[int]:
        x = self.func.unapply(y, self.const)

        if self.cond is None:
            return [x]

        result: list[int] = []

        # We are looking for solutions in x to the equation 
        # 
        # y = { f(x)  if x < b
        #     { x     otherwise
        #
        # (replace < with the appropriate comparison operator). If x < b, then
        # y = f(x) and x = f^-1(y). Otherwise, we have y = x. Hence f^-1(y) is
        # a solution if f^-1(y) < b, and y is a solution if y >= b, and these
        # are the only two solutions.
        #
        # So the number of solutions is:
        # 
        # - 0 if f^-1(y) >= b and y < b
        #        y < b <= f^-1(y)
        #
        # - 1 if (f^-1(y) >= b and y >= b) or (f^-1(y) < b and y < b)
        #
        # - 2 if f^-1(y) < b and y >= b
        #        f^-1(y) < b <= y
        # 

        if self.cond.eval(x):
            result.append(x)

        if not self.cond.eval(y):
            result.append(y)

        # Now, assuming the operator is x+a, the solutions are
        # y - a if y - a < b, and y if y >= b.
        # y - a if y < a + b, and y if y >= b.
        # 

        return result

def parse(ip: str) -> Generator[Instruction]:
    for line in ip.splitlines():
        m = None

        if (m := ADD_PAT.match(line)) is not None:
            ins = 'x+a'
        elif (m := SUB_PAT.match(line)) is not None:
            ins = 'a-x'

        assert m is not None, line
        
        a, op, b = m.groups()

        if op is None:
            cond = None
        else:
            assert b is not None
            cond = Condition(Op(op), int(b))

        yield Instruction(Func(ins), int(a), cond)

def get_output(program: Iterable[Instruction], x: int) -> int:
    for ins in program:
        x = ins.apply(x)

    return x

def p1(ip: str) -> int:
    return get_output(parse(ip), 2026)

# def get_input_bounds(program: list[Instruction], y: int) -> tuple[int, int]:
#     bounds = (y, y)

#     for ins in reversed(program):
#         ins.unapply()

def get_inputs(program: list[Instruction], y: int) -> range:
    # ys = {y}
    min_y = y
    max_y = y

    for i, ins in enumerate(reversed(program)):
        # hypothesis (not proved, just from observation):
        # the ys are always a set of consecutive numbers
        # (for the actual input at least, not the example)

        print(i, ins, min_y, max_y)
        # input()
        # print(sorted(ys))
        # print()

        # xs: set[int] = set()

        # for y in ys:
        #     xs.update(ins.unapply(y))

        min_x = None
        max_x = None

        for y in (min_y, max_y):
            xs = ins.unapply(y)

            if xs:
                if min_x is None or min(xs) < min_x:
                    min_x = min(xs)
                if max_x is None or max(xs) > max_x:
                    max_x = max(xs)

        assert min_x is not None
        assert max_x is not None
        min_y = min_x
        max_y = max_x

    return range(min_y, max_y + 1)

    return 

    if not program:
        return [y]

    *program, ins = program
    result: list[int] = []

    for x in ins.unapply(y):
        result.extend(get_inputs(program, x))

    return result

def inputs_csv(ip: str) -> str:
    program = list(parse(ip))
    inputs = get_inputs(program, 2026)
    return ', '.join(map(str, sorted(inputs)))

def p2(ip: str) -> int:
    program = list(parse(ip))

    # while True:
    #     val = int(input())
    #     print(f'f({val} = {get_output(program, val)}')

    inputs = get_inputs(program, 2026)
    print(inputs)
    return len(inputs)

def p2(ip: str) -> int:
    program = list(parse(ip))
    pp: list[int] = []

    for ins in program:
        if (cond := ins.cond) is not None:
            for ep in cond.as_range():
                if ep is not None:
                    pp.append(ep)

    # for each range, we can find the set of instructions that apply within that
    # range