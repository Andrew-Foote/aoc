import pytest
from hypothesis import given
from hypothesis import strategies as st
from solutions.python.y2019.intcode import parse, run, disassemble

@pytest.mark.parametrize('in_,out', [
    ('1,9,10,3,2,3,11,0,99,30,40,50', '3500,9,10,70,2,3,11,0,99,30,40,50'),
    ('1,0,0,0,99', '2,0,0,0,99'),
    ('2,3,0,3,99', '2,3,0,6,99'),
    ('2,4,4,5,99,0', '2,4,4,5,99,9801'),
    ('1,1,1,4,99,5,6,0,99', '30,1,1,4,2,5,6,0,99'),
    ('1002,4,3,4,33', '1002,4,3,4,99')
])
def test_run(in_: str, out: str) -> None:
    program = parse(in_)
    run(program)
    assert ','.join(map(str, program)) == out

def test_disassemble() -> None:
    program = parse('1,9,10,3,2,3,11,0,99,30,40,50')
    assert disassemble(program) == '''\
[0-3] $3 := $9 + $10
[4-7] $0 := $3 * $11
[8] halt
[9] .30
[10] .40
[11] .50'''

@given(st.integers())
def test_echo(ip: int) -> None:
    src = '3,0,4,0,99'
    program = parse(src)
    ops: list[int] = []
    run(program, lambda: ip, lambda v: ops.append(v))
    assert ops == [ip]

@given(st.integers())
def test_is_8_posmode(ip: int) -> None:
    src = '3,9,8,9,10,9,4,9,99,-1,8'
    program = parse(src)
    ops: list[int] = []
    run(program, (lambda: ip), lambda v: ops.append(v), max_steps=100)
    assert ops == [int(ip == 8)]

@given(st.integers())
def test_is_8_immode(ip: int) -> None:
    src = '3,3,1108,-1,8,3,4,3,99'
    program = parse(src)
    ops: list[int] = []
    run(program, (lambda: ip), lambda v: ops.append(v), max_steps=100)
    assert ops == [int(ip == 8)]

@given(st.integers())
def test_is_lt_8_posmode(ip: int) -> None:
    src = '3,9,7,9,10,9,4,9,99,-1,8'
    program = parse(src)
    ops: list[int] = []
    run(program, (lambda: ip), lambda v: ops.append(v), max_steps=100)
    assert ops == [int(ip < 8)]

@given(st.integers())
def test_is_lt_8_immode(ip: int) -> None:
    src = '3,3,1107,-1,8,3,4,3,99'
    program = parse(src)
    ops: list[int] = []
    run(program, (lambda: ip), lambda v: ops.append(v), max_steps=100)
    assert ops == [int(ip < 8)]

@given(st.integers())
def test_nonzero_posmode(ip: int) -> None:
    src = '3,12,6,12,15,1,13,14,13,4,13,99,-1,0,1,9'
    program = parse(src)
    ops: list[int] = []
    run(program, (lambda: ip), lambda v: ops.append(v), max_steps=100)
    assert ops == [int(ip != 0)]

@given(st.integers())
def test_nonzero_immmode(ip: int) -> None:
    src = '3,3,1105,-1,9,1101,0,0,12,4,12,99,1'
    program = parse(src)
    ops: list[int] = []
    run(program, (lambda: ip), lambda v: ops.append(v), max_steps=1000)
    assert ops == [int(ip != 0)]

@given(st.integers())
def test_d5_larger_example(ip: int) -> None:
    src = (
        '3,21,1008,21,8,20,1005,20,22,107,8,21,20,1006,20,31,'
        '1106,0,36,98,0,0,1002,21,125,20,4,20,1105,1,46,104,'
        '999,1105,1,46,1101,1000,1,20,4,20,1105,1,46,98,99'
    )

    program = parse(src)
    ops: list[int] = []
    run(program, (lambda: ip), lambda v: ops.append(v), max_steps=1000)
    assert ops == [999 if ip < 8 else 1000 if ip == 8 else 1001]

def test_quine() -> None:
    src = '109,1,204,-1,1001,100,1,100,1008,100,16,101,1006,101,0,99'
    program = parse(src)
    ops: list[int] = []
    run(program, writer=lambda v: ops.append(v), max_steps=10000)
    assert ops == [int(d) for d in src.split(',')]

def test_16_digit_number() -> None:
    src = '1102,34915192,34915192,7,4,7,99,0'
    program = parse(src)
    ops: list[int] = []
    run(program, writer=lambda v: ops.append(v), max_steps=10000)
    num, = ops
    assert len(str(num)) == 16

def test_large_number() -> None:
    src = '104,1125899906842624,99'
    program = parse(src)
    ops: list[int] = []
    run(program, writer=lambda v: ops.append(v), max_steps=10000)
    assert ops == [1125899906842624]
