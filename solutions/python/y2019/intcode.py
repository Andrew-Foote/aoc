from collections.abc import Callable
from dataclasses import dataclass
from enum import Enum
from typing import assert_never

def parse(src: str) -> list[int]:
    return [int(i) for i in src.split(',')]

class Mode(Enum):
    POSITION = 0
    IMMEDIATE = 1
    RELATIVE = 2

    @property
    def prefix(self) -> str:
        match self:
            case Mode.POSITION: return '$'
            case Mode.IMMEDIATE: return ''
            case Mode.RELATIVE: return '%'
            case _: assert_never(self)

def get_mode(value: int, param_index: int) -> Mode:
    return Mode((value // 10 ** (param_index + 2)) % 10)

class ArgType(Enum):
    INPUT = 'i'
    OUTPUT = 'o'

@dataclass 
class ProgramState:
    memory: list[int]
    program_counter: int
    relative_base: int

    def memget(self, address: int) -> int:
        if address < 0:
            raise ValueError('negative addresses are invalid')

        if address >= len(self.memory):
            return 0
        
        return self.memory[address]

    def memset(self, address: int, value: int) -> None:
        if address < 0:
            raise ValueError('negative addresses are invalid')

        memsize = len(self.memory)

        if address >= memsize:
            print(f'extending memory to {address + 1}')
            self.memory.extend([0] * (address + 1 - memsize))

        self.memory[address] = value

    def get_args(self, schema: str) -> list[int]:
        memget = self.memget
        pc = self.program_counter
        rb = self.relative_base

        parsed_schema = [ArgType(char) for char in schema]
        args: list[int] = []

        for param_index, arg_type in enumerate(parsed_schema):
            base_arg = memget(pc + param_index + 1)
            mode = get_mode(memget(pc), param_index)

            match arg_type:
                case ArgType.OUTPUT:
                    match mode:
                        case Mode.POSITION:
                            arg = base_arg
                        case Mode.RELATIVE:
                            arg = base_arg + rb
                        case _:
                            raise RuntimeError(
                                f'invalid mode {mode} for output arg type'
                            )
                case ArgType.INPUT:
                    match mode:
                        case Mode.POSITION:
                            arg = memget(base_arg)
                        case Mode.IMMEDIATE:
                            arg = base_arg
                        case Mode.RELATIVE:
                            arg = memget(base_arg + rb)
                        case _:
                            raise RuntimeError(
                                f'invalid mode {mode} for input arg type'
                            )

            args.append(arg)

        return args

def read_zero() -> int:
    return 0

def write_nothing(v: int) -> None:
    pass

def run(
    mem: list[int],
    reader: Callable[[], int]=read_zero, 
    writer: Callable[[int], None]=write_nothing,
    *,
    max_steps: int | None=None
) -> None:

    state = ProgramState(mem, 0, 0)
    i = 0

    while True:
        i += 1

        if max_steps is not None and i > max_steps:
            raise RuntimeError('max steps exceeded')

        current = state.memget(state.program_counter)
        opcode = current % 100

        match opcode:
            case 1:
                a, b, c = state.get_args('iio')
                state.memset(c, a + b)
                state.program_counter += 4
            case 2:
                a, b, c = state.get_args('iio')
                state.memset(c, a * b)
                state.program_counter += 4
            case 3:
                a, = state.get_args('o')
                state.memset(a, reader())
                state.program_counter += 2
            case 4:
                a, = state.get_args('i')
                writer(a)
                state.program_counter += 2
            case 5:
                a, b = state.get_args('ii')
                state.program_counter = (
                    b if a else state.program_counter + 3
                )
            case 6:
                a, b = state.get_args('ii')
                state.program_counter = (
                    b if not a else state.program_counter + 3
                )
            case 7:
                a, b, c = state.get_args('iio')
                state.memset(c, int(a < b))
                state.program_counter += 4
            case 8:
                a, b, c = state.get_args('iio')
                state.memset(c, int(a == b))
                state.program_counter += 4
            case 9:
                a, = state.get_args('i')
                state.relative_base += a
                state.program_counter += 2
            case 99:
                return
            case _:
                raise ValueError(
                    f'unknown opcode {opcode} at position '
                    f'{state.program_counter}'
                )

def disassemble(code: list[int]) -> str:
    lines: list[str] = []
    offset: int = 0
    next_offset: int = 0

    def get_args(n: int) -> list[str]:
        nonlocal next_offset
        args: list[str] = []

        for i in range(n):
            arg = code[offset + i + 1]
            mode = get_mode(code[offset], i)
            args.append(f'{mode.prefix}{arg}')

        next_offset = offset + n + 1
        return args

    while offset < len(code):
        current = code[offset]
        opcode = current % 100

        match opcode:
            case 1:
                a, b, c = get_args(3)
                line = f'{c} := {a} + {b}'
            case 2:
                a, b, c = get_args(3)
                line = f'{c} := {a} * {b}'
            case 3:
                a, = get_args(1)
                line = f'{a} := read'
            case 4:
                a, = get_args(1)
                line = f'write {a}'
            case 5:
                a, b = get_args(2)
                line = f'if {a} != 0 goto {b}'
            case 6:
                a, b = get_args(2)
                line = f'if {a} = 0 goto {b}'
            case 7:
                a, b, c = get_args(3)
                line = f'{c} := {a} < {b}'
            case 8:
                a, b, c = get_args(3)
                line = f'{c} := {a} = {b}'
            case 9:
                a, = get_args(1)
                line = f'base += {a}'
            case 99:
                get_args(0)
                line = 'halt'
            case _:
                get_args(0)
                line = f'.{current}'

        prefix = (
            f'[{offset}]' if next_offset == offset + 1
            else f'[{offset}-{next_offset - 1}]'
        )

        lines.append(f'{prefix} {line}')
        offset = next_offset

    return '\n'.join(lines)

if __name__ == '__main__':
    from aoc import get_local_input
    from pathlib import Path

    year = 2019

    for day in (2, 5, 7, 9, 11, 13):
        src = get_local_input(year, day)

        if src is None:
            raise Exception(f'input for day {day} could not be found')

        code = parse(src)
        dis = disassemble(code)
        dis_path = Path('input') / str(year) / f'{day}_dis.txt'
        dis_path.write_text(dis)