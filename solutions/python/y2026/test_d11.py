from typing import Literal
import pytest
from hypothesis import given
from hypothesis import strategies as st
from solutions.python.y2026.d11 import (
    compose_exprs, compose_instructions, Expr, Inf, Instruction, Interval,
    intervals_from_partition
)

def test_inf() -> None:
    assert Inf.POS + Inf.POS == Inf.POS
    assert Inf.NEG + Inf.NEG == Inf.NEG
    assert Inf.POS - Inf.NEG == Inf.POS
    assert Inf.NEG - Inf.POS == Inf.NEG
    assert Inf.POS + 100 == Inf.POS
    assert -100 + Inf.POS == Inf.POS
    assert -1 + Inf.NEG == Inf.NEG
    assert Inf.NEG + 1 == Inf.NEG
    assert Inf.POS - 100 == Inf.POS
    assert Inf.NEG - 1 == Inf.NEG
    assert 100 - Inf.POS == Inf.NEG
    assert 1 - Inf.NEG == Inf.POS

def test_intervals_from_partition() -> None:
    assert list(intervals_from_partition([3, 7, 10])) == [
        Interval(Inf.NEG, 3),
        Interval(4, 7),
        Interval(8, 10),
        Interval(11, Inf.POS)
    ]

@pytest.mark.parametrize('pieces,image,preimage', [
    ({Interval.full(): Expr.id()}, 0, {0}),
    ({Interval.full(): Expr.id()}, 1, {1}),
    ({Interval.full(): Expr(1, 2)}, 0, {-2}),
    ({Interval.full(): Expr(-1, 2)}, 0, {2}),
    ({
        Interval(Inf.NEG, 0): Expr(1, 2),
        Interval(1, Inf.POS): Expr(-1, 2)
    }, 0, {-2, 2})
])
def test_preimage(
    pieces: dict[Interval, Expr], image: int, preimage: set[int]
) -> None:

    assert set(Instruction(pieces).preimage(image)) == preimage

###

st_signs = st.one_of(st.just(1), st.just(-1))
st_exprs = st.builds(Expr, st_signs, st.integers())

@given(st_exprs, st.integers())
def test_expr_inverse(e1: Expr, x: int) -> None:
    e2 = e1.inverse()
    assert e1(e2(x)) == x == e2(e1(x))

@given(st_exprs, st_exprs, st.integers())
def test_expr_compose(e1: Expr, e2: Expr, x: int) -> None:
    assert e1(e2(x)) == compose_exprs(e1, e2)(x)

@given(st_exprs)
def test_expr_inverse_eqn(e1: Expr) -> None:
    e2 = e1.inverse()
    assert compose_exprs(e1, e2) == Expr.id() == compose_exprs(e2, e1)

st_intervals = st.builds(Interval, st.integers(), st.integers())

@given(st_intervals, st_intervals, st.integers())
def test_interval_intersection(i1: Interval, i2: Interval, x: int) -> None:
    assert (x in i1 & i2) == (x in i1 and x in i2)

@given(st.lists(st.integers(), unique=True).map(sorted))
def test_intervals_from_partition_2(partition: list[int]) -> None:
    intervals = list(intervals_from_partition(partition))
    assert intervals
    assert intervals[0].lb == Inf.NEG
    assert intervals[-1].ub == Inf.POS

@st.composite
def st_instructions(draw):
    partition = draw(st.lists(st.integers(), unique=True).map(sorted))
    intervals = list(intervals_from_partition(partition))
    n = len(intervals)
    exprs = draw(st.lists(st_exprs, min_size=n, max_size=n))
    return Instruction(dict(zip(intervals, exprs)))

#@example([0, 0, 0, 1])
@given(st_instructions(), st_instructions())
def test_instruction_composition_is_total(
    ins1: Instruction, ins2: Instruction
) -> None:

    comp = compose_instructions(ins1, ins2)
    intervals = sorted(comp.pieces)
    assert intervals[0].lb == Inf.NEG
    assert intervals[-1].ub == Inf.POS

# f(f^-1({y})) = {y}
# because f^-1({y}) is a subset of {x : f(x) = y}
@given(st_instructions(), st.integers())
def test_preimage_2(ins: Instruction, y: int) -> None:
    assert all(ins(x) == y for x in ins.preimage(y))

@given(st_instructions(), st.integers())
def test_preimage_3(ins: Instruction, y: int) -> None:
    subset_of_preimage = {x for x in range(-50, 50) if ins(x) == y}
    assert subset_of_preimage.issubset(ins.preimage(y))
