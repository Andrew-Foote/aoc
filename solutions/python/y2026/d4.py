test_inputs = [
    ('example1', '''\
rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???''', [
        ('p1', 16)
    ])
]

from collections.abc import Generator
import itertools as it

def period(s: str) -> int:
    n = len(s)

    for i in range(1, n + 1):
        q, r = divmod(n, i)

        if r == 0:
            if s[:i] * q == s:
                return i

    assert False

COLOURS = 'roygbv'

def colourings(barcode: str) -> Generator[str]:
    unknowns = [i for i in range(len(barcode)) if barcode[i] == '?']
    combs = it.combinations_with_replacement(COLOURS, len(unknowns))

    for comb in combs:
        chars = list(barcode)

        for i, unknown in enumerate(unknowns):
            chars[unknown] = comb[i]

        yield ''.join(chars)

def p1(ip: str) -> int:
    barcodes = ip.splitlines()

    # we need to come up with instructions for each barcode
    # each instruction is a colour, and the instructions come in an ordered list
    # given a sequence of instructions, the printer can produce that sequence
    # and any repetition of that sequence
    # the cost of a sequence is its length
    # and ?s are where the printer can output any colour

    # for a barcode with no ?s in it, it would suffice to check for peridocity
    # and return the period
    # for a barcode which does have ?s, as a perhaps inefficient starting point,
    # we could iterate over all possible subsittutions within the ?s and then
    # do the no-?s thing

    periods: list[int] = []

    for barcode in barcodes:
        min_period = None

        for colouring in colourings(barcode):
            p = period(colouring)
            print(f'period for {colouring}: {p}')

            if min_period is None or p < min_period:
                min_period = p

        input()

        assert min_period is not None
        periods.append(min_period)        

    return sum(periods)

