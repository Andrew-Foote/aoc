from dataclasses import dataclass, field
from enum import Enum
import random
import functools as ft
from solutions.python.y2019.intcode import parse, run, disassemble

class Tile(Enum):
    EMPTY = 0
    WALL = 1
    BLOCK = 2
    PADDLE = 3
    BALL = 4

@dataclass
class State:
    screen: dict[tuple[int, int], Tile] = field(default_factory=dict)
    outputs_received: list[int] = field(default_factory=list)
    current_score: int | None = None
    inputs_requested: int = 0

    def receive_output(self, value: int) -> None:
        outputs_received = self.outputs_received
        outputs_received.append(value)

        if len(outputs_received) == 3:
            match outputs_received:
                case [-1, 0, new_score]:
                    self.current_score = new_score
                case [x, y, tile_id]:
                    self.screen[x, y] = Tile(tile_id)

            self.outputs_received.clear()

    def provide_input(self) -> int:
        assert sum(1 for tile in self.screen.values() if tile == Tile.PADDLE) == 1
        assert sum(1 for tile in self.screen.values() if tile == Tile.BALL) == 1

        self.inputs_requested += 1
        return random.randint(-1, 1)

def p1(ip: str) -> int:
    mem = parse(ip)
    state = State()
    run(mem, writer=state.receive_output)
    return sum(1 for _, tile in state.screen.items() if tile == Tile.BLOCK)

def p2(ip: str) -> int:
    mem = parse(ip)
    mem[0] = 2
    state = State()

    run(mem, state.provide_input, state.receive_output)

    # ok so now that we've put in 2 the program will be expecting inputs
    # each input is either 0, -1 or 1, corresponding to pos of the joystick
    # we need to find the right sequence of inputs that will break all the
    # balls
    # (maybe that corresponds to ending the program?)
    # maybe incorrect inputs result in a loop?

    # the number of inputs requested is not the same for every sequence of
    # inputs given
    # but it seems like every sequence of inputs terminates

    # ok so assume there's only going to be one paddle tile, and one ball tile

    print(state.inputs_requested)
    print(disassemble(ip))
    return 0