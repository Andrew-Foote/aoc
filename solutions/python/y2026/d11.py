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
        ('p2', 40)
    ] 
)]

# 412, 415, 416, 421, 422, 423, 424, 429, 430, 433, 438, 441, 442, 447,
448, 449, 450, 455, 456, 459, 460, 463, 464, 469, 470, 471, 472, 477,
478, 481, 486, 489, 490, 495, 496, 497, 498, 503, 504, 507

from collections.abc import Generator, Iterable
import re

ADD_PAT = re.compile(r'acc = acc \+ (-?\d+)(?: if acc ([<>]) (-?\d+))?')
SUB_PAT = re.compile(r'acc = (-?\d+) - acc(?: if acc ([<>]) (-?\d+))?')

Instruction = tuple[str, int, tuple[str, int] | None]

def apply(ins: str, x: int, a: int) -> int:
    if ins == 'add':
        return x + a
    elif ins == 'sub':
        return a - x

    assert False

def unapply(ins: str, y: int, a: int) -> int:
    if ins == 'add':
        return y - a
    elif ins == 'sub':
        return a - y

    assert False

def compare(op: str, x: int, a: int) -> bool:
    if op == '<':
        return x < a
    elif op == '>':
        return x > a

    assert False

def parse(ip: str) -> Generator[Instruction]:
    for line in ip.splitlines():
        m = None

        if (m := ADD_PAT.match(line)) is not None:
            ins = 'add'
        elif (m := SUB_PAT.match(line)) is not None:
            ins = 'sub'

        assert m is not None, line
        
        x, op, y = m.groups()

        if op is None:
            cond = None
        else:
            assert y is not None
            cond = op, int(y)

        yield ins, int(x), cond

def get_output(program: Iterable[Instruction],  input_: int) -> int:
    for ins, y, cond in program:
        if cond is not None:
            op, z = cond

            if op == '<' and not input_ < z:
                continue
            if op == '>' and not input_ > z:
                continue

        if ins == 'add':
            input_ = input_ + y
        elif ins == 'sub':
            input_ = y - input_

    return input_

def p1(ip: str) -> int:
    return get_output(parse(ip), 2026)

def get_inputs(program: list[Instruction], output: int) -> list[int]:
    if len(program) == 1:
        print(program, output)
    
    if not program:
        return [output]

    ins, a, cond = program[-1]
    program = program[:-1]
    x = unapply(ins, output, a)

    if cond is None:
        return get_inputs(program, x)

    op, b = cond
    result: list[int] = []

    if compare(op, x, b):
        result.extend(get_inputs(program, x))

    if not compare(op, output, b):
        result.extend(get_inputs(program, output))

    return result

def p2(ip: str) -> int:
    program = list(parse(ip))
    output = 2026
    inputs = get_inputs(program, output)
    print(inputs)
    return len(inputs)

