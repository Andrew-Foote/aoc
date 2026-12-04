# adapted from solution written in 2019

from collections import deque
from collections.abc import Callable, Generator
from dataclasses import dataclass
from typing import Literal, overload

def digits(n: int) -> Generator[int]:
    while n > 0:
        yield n % 10
        n //= 10

type Offset = slice | int

class Memory:
    def __init__(self, cells: list[int]) -> None:
        self.cells = list(cells)

    def add_index(self, index: Offset) -> None:
        last_index = index.stop if isinstance(index, slice) else index

        if last_index < len(self.cells):
            return

        if len(self.cells) < last_index:
            self.cells.extend([0] * ((last_index + 1) - len(self.cells)))

    @overload
    def __getitem__(self, index: int) -> int:
        ...

    @overload
    def __getitem__(self, index: slice) -> list[int]:
        ...

    def __getitem__(self, index):
        self.add_index(index)
        return self.cells[index]

    def __setitem__(self, index: Offset, value) -> None:
        self.add_index(index)
        self.cells[index] = value

@dataclass
class Op:
    callable_: Callable

    # True = input parameter
    # False = output parameter
    params: list[bool]

class ProgramMemory(Memory):
    OPCODE_MAP: dict[int, Op] = {}

    read_queue: deque[str]
    write_queue: deque[str]
    debug: bool

    def __init__(self, cells: list[int], counter: int=0) -> None:
        super().__init__(cells)
        self.counter = counter
        self.read_queue = deque()
        self.write_queue = deque()
        self.debug = False

    @overload
    def offset2index(self, offset: int) -> int:
        ...

    @overload
    def offset2index(self, offset: slice) -> slice:
        ...

    def offset2index(self, offset):
        if isinstance(offset, slice):
            new_start = None if offset.start is None else offset.start + self.counter
            new_stop = None if offset.stop is None else offset.stop + self.counter

            return slice(new_start, new_stop, offset.step)
        else:
            return offset + self.counter

    @overload
    def get_offset(self, offset: int) -> int:
        ...

    @overload
    def get_offset(self, offset: slice) -> list[int]:
        ...

    def get_offset(self, offset):
        return self[self.offset2index(offset)]

    def set_offset(self, offset: Offset, value: int) -> None:
        self[self.offset2index(offset)] = value

    def halt(self) -> None:
        self.counter = -1

    def add(self, a: int, b: int, c: int) -> None:
        self[c] = a + b

    def multiply(self, a: int, b: int, c: int) -> None:
        self[c] = a * b

    def read(self, a: int) -> None:
        try:
            recv = self.read_queue.popleft()
        except IndexError:
            raise RuntimeError('no input supplied')

        self[a] = int(recv)

    def write(self, a: int) -> None:
        self.write_queue.append(str(a))

    def jump_true(self, a: int, b: int) -> Literal[True] | None:
        if a:
            self.counter = b
            return True

        return None

    def jump_false(self, a: int, b: int) -> Literal[True] | None:
        if not a:
            self.counter = b
            return True

        return None

    def less_than(self, a: int, b: int, c: int) -> None:
        self[c] = int(a < b)

    def equals(self, a: int, b: int, c: int) -> None:
        self[c] = int(a == b)

    def step(self) -> None:
        modes_code, opcode = divmod(self.get_offset(0), 100)
        op = self.OPCODE_MAP[opcode]
        modes = list(digits(modes_code))
        mode_count = len(modes)
        param_count = len(op.params)

        if mode_count < param_count:
            modes.extend([0] * (param_count - mode_count))

        self.counter += 1
        params = self.get_offset(slice(0, param_count))

        for i, param, is_input_param, mode in zip(range(param_count), params, op.params, modes):
            if is_input_param and mode == 0:
                params[i] = self[params[i]]          

        if self.debug:
            print(f'{op.callable_.__name__}{params}')

        counter_modified = op.callable_(self, *params)

        if counter_modified is None:
            self.counter += param_count

    def run(self) -> None:
        while self.counter >= 0:
            self.step()

HALT = Op(ProgramMemory.halt, [])
ADD = Op(ProgramMemory.add, [True, True, False])
MULTIPLY = Op(ProgramMemory.multiply, [True, True, False])
READ = Op(ProgramMemory.read, [False])
WRITE = Op(ProgramMemory.write, [True])
JUMP_TRUE = Op(ProgramMemory.jump_true, [True, True])
JUMP_FALSE = Op(ProgramMemory.jump_false, [True, True])
LESS_THAN = Op(ProgramMemory.less_than, [True, True, False])
EQUALS = Op(ProgramMemory.equals, [True, True, False])

ProgramMemory.OPCODE_MAP = {
    99: HALT,
    1: ADD,
    2: MULTIPLY,
    3: READ,
    4: WRITE,
    5: JUMP_TRUE,
    6: JUMP_FALSE,
    7: LESS_THAN,
    8: EQUALS,
}

def p1(ip: str) -> int:
    program = ProgramMemory(list(map(int, ip.split(','))))
    program.read_queue.append('1')
    program.run()
    code = program.write_queue.pop()
    return int(code)

def p2(ip: str) -> int:
    program = ProgramMemory(list(map(int, ip.split(','))))
    print(program.cells)
    program.read_queue.append('5')
    program.run()
    code = program.write_queue.pop()
    return int(code)