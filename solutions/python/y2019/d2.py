# adapted from solution written in 2019

def run(program: list[int]) -> None:
    counter = 0

    while True:
        opcode = program[counter]

        if opcode == 99:
            break
        elif opcode == 1:
            a, b, c = program[counter + 1:counter + 4]
            program[c] = program[a] + program[b]
        elif opcode == 2:
            a, b, c = program[counter + 1:counter + 4]
            program[c] = program[a] * program[b]
        else:
            raise ValueError(f'unknown opcode {opcode} at position {counter}')

        counter += 4

def test(program: list[int], noun: int, verb: int) -> int:
    program = program.copy()
    program[1] = noun
    program[2] = verb
    run(program)
    return program[0]

def parse(ip: str) -> list[int]:
    return list(map(int, ip.split(',')))

def p1(ip: str) -> int:
    return test(parse(ip), 12, 2)

def p2(ip: str) -> int:
    program = parse(ip)

    for noun in range(100):
        for verb in range(100):
            if test(program, noun, verb) == 19690720:
                return 100 * noun + verb

    assert False
