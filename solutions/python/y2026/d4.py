test_inputs = [
    ('example1', '''\
rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???''', [
        ('p1', 16)
    ]),
    ('example2', '''\
rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r''', [
        ('p2', 16)
    ])
]

from collections.abc import Generator
import itertools as it

def period(s: str) -> int:
    n = len(s)

    for i in range(1, n + 1):
        q, r = divmod(n, i)

        if s[:i] * q + s[:i][:r] == s:
            return i

    assert False

COLOURS = 'roygbv'

def colourings(barcode: str) -> Generator[str]:
    unknowns = [i for i in range(len(barcode)) if barcode[i] == '?']
    combs = it.product(COLOURS, repeat=len(unknowns))

    for comb in combs:
        chars = list(barcode)

        for i, unknown in enumerate(unknowns):
            chars[unknown] = comb[i]

        yield ''.join(chars)


def min_period(barcode: str) -> int:
    n = len(barcode)

    for possible_period in range(1, n + 1):
        for r in range(possible_period):
            chars = barcode[r::possible_period]

            if len(set(chars) - {'?'}) > 1:
                break
        else:
            return possible_period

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

    # periods: list[int] = []

    # i = 0
    # for barcode in barcodes:
    #     print(f'barcode {i} : {barcode}')
    #     i += 1
    #     min_period = None

    #     for colouring in colourings(barcode):
    #         p = period(colouring)

    #         if min_period is None or p < min_period:
    #             min_period = p

    #     assert min_period is not None
    #     periods.append(min_period)        

    # return sum(periods)

    # o? ?v ?? ?y
    # its period will be at most len = 8
    # it can't be period 1 because o appears at index 0 (div by 1)
    #   but v appears at index 3 (div by 1)
    # it can't be period 2 because v appears at index 3 (odd)
    #   but y appears at index 7 (odd)
    # it can't be period 3 because o appears at index 0 (= 0 mod 3)
    #   but v appears at index 3 (= 0 mod 3)
    # it can't be period 4 because v appears at index 3 (= 3 mod 4)
    #   but y appears at index 7 (= 3 mod 4)

    # ok so here's an alternate strategy

    periods: list[int] = []

    i = 0
    for barcode in barcodes:
        print(f'barcode {i} : {barcode}')
        i += 1
        periods.append(min_period(barcode))        

    return sum(periods)

def p2(ip: str) -> int:
    barcodes = ip.splitlines()
    barcode = ''.join(barcodes)
    return min_period(barcode)