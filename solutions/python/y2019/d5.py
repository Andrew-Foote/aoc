# adapted from solution written in 2019

from solutions.python.y2019.intcode import parse, run

def p1(ip: str) -> int:
    program = parse(ip)
    outputs: list[int] = []
    run(program, lambda: 1, lambda v: outputs.append(v))
    assert all(output == 0 for output in outputs[:-1])
    return outputs[-1]

def p2(ip: str) -> int:
    program = parse(ip)
    outputs: list[int] = []
    run(program, lambda: 5, lambda v: outputs.append(v))
    assert all(output == 0 for output in outputs[:-1])
    return outputs[-1]