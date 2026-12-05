from collections.abc import Callable
from enum import Enum

def parse(src: str) -> list[int]:
    return [int(i) for i in src.split(',')]

class Mode(Enum):
    POSITION = 0
    IMMEDIATE = 1

def get_mode(value: int, param_index: int) -> Mode:
    return Mode((value // 10 ** (param_index + 2)) % 10)

class ArgType(Enum):
    INPUT = 'i'
    OUTPUT = 'o'

def get_args(program: list[int], pc: int, schema: str) -> list[int]:
    parsed_schema = [ArgType(char) for char in schema]
    args: list[int] = []

    for param_index, arg_type in enumerate(parsed_schema):
        base_arg = program[pc + param_index + 1]
        mode = get_mode(program[pc], param_index)

        match arg_type:
            case ArgType.OUTPUT:
                assert mode == Mode.POSITION
                arg = base_arg
            case ArgType.INPUT:
                match mode:
                    case Mode.POSITION:
                        arg = program[base_arg]
                    case Mode.IMMEDIATE:
                        arg = base_arg

        args.append(arg)

    return args

def read_zero() -> int:
    return 0

def write_nothing(v: int) -> None:
    pass

def run(
    program: list[int],
    reader: Callable[[], int]=read_zero, 
    writer: Callable[[int], None]=write_nothing,
    *,
    max_steps: int | None=None
) -> None:

    pc = 0
    i = 0

    while True:
        i += 1

        if max_steps is not None and i > max_steps:
            raise RuntimeError('max steps exceeded')

        current = program[pc]
        opcode = current % 100

        match opcode:
            case 1:
                a, b, c = get_args(program, pc, 'iio')
                program[c] = a + b
                pc += 4
            case 2:
                a, b, c = get_args(program, pc, 'iio')
                program[c] = a * b
                pc += 4
            case 3:
                a, = get_args(program, pc, 'o')
                program[a] = reader()
                pc += 2
            case 4:
                a, = get_args(program, pc, 'i')
                writer(a)
                pc += 2
            case 5:
                a, b = get_args(program, pc, 'ii')
                pc = b if a else pc + 3
            case 6:
                a, b = get_args(program, pc, 'ii')
                pc = b if not a else pc + 3
            case 7:
                a, b, c = get_args(program, pc, 'iio')
                program[c] = int(a < b)
                pc += 4
            case 8:
                a, b, c = get_args(program, pc, 'iio')
                program[c] = int(a == b)
                pc += 4
            case 99:
                return
            case _:
                raise ValueError(f'unknown opcode {opcode} at position {pc}')