from solutions.python.y2019.intcode import parse, run

def p1(ip: str) -> int:
    mem = parse(ip)
    ops: list[int] = []
    run(mem, lambda: 1, lambda v: ops.append(v))
    assert len(ops) == 1
    return ops[-1]

def p2(ip: str) -> int:
    mem = parse(ip)
    ops: list[int] = []
    run(mem, lambda: 2, lambda v: ops.append(v))
    assert len(ops) == 1
    return ops[-1]