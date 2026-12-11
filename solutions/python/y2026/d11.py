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
        ('p1', 3545)
    ] 
)]

from collections.abc import Generator
import re

ADD_PAT = re.compile(r'acc = acc \+ (-?\d+)(?: if acc ([<>]) (-?\d+))?')
SUB_PAT = re.compile(r'acc = (-?\d+) - acc(?: if acc ([<>]) (-?\d+))?')

def parse(ip: str) -> Generator[tuple[str, int, tuple[str, int] | None]]:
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

def p1(ip: str) -> int:
    x = 2026

    for ins, y, cond in parse(ip):
        if cond is not None:
            op, z = cond

            if op == '<' and not x < z:
                continue
            if op == '>' and not x > z:
                continue

        if ins == 'add':
            x = x + y
        elif ins == 'sub':
            x = y - x

    return x