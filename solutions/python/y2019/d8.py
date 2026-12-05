# p1 solution is adapted from one written in 2019, however
# that's where i stopped back then so the p2 solution is new

test_inputs = [
    ('example1', '123456789012,3,2', [
        ('p1', 1)
    ]),
]

from collections.abc import Generator
import itertools as it
from solutions.python.lib.grid2 import Grid, Point

def parse(ip: str) -> tuple[list[int], int, int]:
    # the input is a list of digits
    parts = ip.strip().split(',')
    src = [int(d) for d in parts[0]]

    if len(parts) == 1:
        width = 25
        height = 6
    else:
        assert len(parts) == 3
        width = int(parts[1])
        height = int(parts[2])

    return src, width, height

def layers(src: list[int], width: int, height: int) -> Generator[list[int]]:
    # each digit represents the colour of a pixel
    # the pixels corresponding to the digits go left to right, top to bottom,
    # and earlier layer to later layer (in that order)

    yield from it.batched(src, width * height)

def p1(ip: str) -> int:
    # the image is 25 pixels wide and 6 digits tall
    # we want the layer with the fewest 0 digits
    src, width, height = parse(ip)

    layer = min(
        layers(src, width, height), 
        key=lambda layer: sum(1 for digit in layer if digit == 0)
    )

    # the answer is the number of 1 digits times the number of 2 digits

    return (
        sum(1 for digit in layer if digit == 1) 
        * sum(1 for digit in layer if digit == 2)
    )

def p2(ip: str) -> str:
    # within a layer 0 is black, 1 is white, 2 is transparent
    # first layer is front, last layer is black

    src, width, height = parse(ip)
    layers_ = list(layers(src, width, height))

    pixels = Grid.from_dims(width, height, '2')

    for layer in layers_:
        for i, pixel in enumerate(layer):
            y, x = divmod(i, width)
            p = Point(x, y)

            if pixels[p] == '2' and pixel != '2':
                pixels[p] = str(pixel)

    def draw(p: Point) -> str:
        v = pixels[p]

        if v == '0':
            return ' '
        else:
            return '#'

    return pixels.rect().picture(draw)