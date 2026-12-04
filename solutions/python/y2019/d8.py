# p1 solution is adapted from one written in 2019, however
# that's where i stopped back then so the p2 solution is new

from collections.abc import Generator

def parse(ip: str) -> list[int]:
    return list(map(int, ip.strip()))

def layers(digits: list[int], width: int, height: int) -> Generator[list[int]]:
    column_count = 0
    row_count = 0
    layer: list[int] = []

    for digit in digits:
        layer.append(digit)

        if column_count == width - 1:
            column_count = 0

            if row_count == height - 1:
                row_count = 0
                yield layer
                layer = []
            else:
                row_count += 1
        else:
            column_count += 1

def p1(ip: str) -> int:
    layer = min(
        layers(parse(ip), 25, 6), 
        key=lambda layer: sum(1 for digit in layer if digit == 0)
    )

    return (
        sum(1 for digit in layer if digit == 1) 
        * sum(1 for digit in layer if digit == 2)
    )