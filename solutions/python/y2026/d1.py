test_inputs = [
    ('example', '''\
57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76''', [
        ('p1', 186276),
        ('p2', 193050),
    ])
]

from collections import Counter
import math

def p1(ip: str) -> int:
    ids = [int(line) for line in ip.splitlines()]
    most_common = Counter(ids).most_common(3)
    return math.prod(value for value, count in most_common)

def p2(ip: str) -> int:
    ids = [int(line) for line in ip.splitlines()]
    least_common = Counter(ids).most_common()[-3:]
    return math.prod(value for value, count in least_common)
