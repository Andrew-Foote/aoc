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

COLOURS = 'roygbv'

def min_period(barcode: str) -> int:
    for possible_period in range(1, len(barcode) + 1):
        for r in range(possible_period):
            chars = barcode[r::possible_period]

            if len(set(chars) - {'?'}) > 1:
                break
        else:
            return possible_period

    assert False

def p1(ip: str) -> int:
    barcodes = ip.splitlines()
    return sum(map(min_period, barcodes))

def p2(ip: str) -> int:
    barcode = ''.join(ip.splitlines())
    return min_period(barcode)