# adapted from solution written in 2019
from solutions.python.y2019.intcode import parse, run, disassemble

def test(program: list[int], noun: int, verb: int) -> int:
    program = program.copy()
    program[1] = noun
    program[2] = verb
    run(program)
    return program[0]

def p1(ip: str) -> int:
    return test(parse(ip), 12, 2)

def p2(ip: str) -> int:
    program = parse(ip)

    for noun in range(100):
        for verb in range(100):
            if test(program, noun, verb) == 19690720:
                return 100 * noun + verb

    assert False
