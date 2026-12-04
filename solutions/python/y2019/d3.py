# adapted from solution written in 2019

from collections.abc import Generator

def path(wire: list[complex]) -> Generator[complex]:
    position: complex = 0

    for vector in wire:
        magnitude = round(abs(vector))
        direction = vector / magnitude        
        for _ in range(magnitude):
            position += direction
            yield position

def manhattan_abs(vector: complex) -> float:
    return abs(vector.real) + abs(vector.imag)

unit_vectors = {
    'R': 1,
    'D': -1j,
    'L': -1,
    'U': 1j,
}

def parse_wire(wire: str) -> list[complex]:
    return [int(token[1:]) * unit_vectors[token[0]] for token in wire.split(',')]

def p1(ip: str) -> int:
    wire1, wire2 = (set(path(parse_wire(wire))) for wire in ip.splitlines())
    return min(round(manhattan_abs(position)) for position in wire1 & wire2)

def p2(ip: str) -> int:
    # inelegant but works
    wire1, wire2 = (
        enumerate(path(parse_wire(wire))) for wire in ip.splitlines()
    )

    wire1_index = {}

    for index, position in wire1:
        if position not in wire1_index:
            wire1_index[position] = index

    wire2_index = {}
    current_min = None

    for index, position in wire2:
        if position not in wire2_index:
            if position in wire1_index:
                index_sum = wire1_index[position] + index

                if current_min is None or index_sum < current_min:
                    current_min = index_sum

            wire2_index[position] = index

    assert current_min is not None
    return current_min + 2