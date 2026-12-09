test_inputs = [
    ('example1', '''\
Seed: abcde
Password start: 60
Password length: 8''', [
        ('p1', 'dceacbed'),
        ('steps_csv', '''\
abcde
abcdea
abcdeacb
abcdeacbedc
abcdeacbedccaed
abcdeacbedccaedebcae
abcdeacbedccaedebcaecdebca
abcdeacbedccaedebcaecdebcaaccdebc
abcdeacbedccaedebcaecdebcaaccdebcdeaccdeb
abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccde
abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccd
abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc'''),
        ('p2', 'edebcaac')
    ])
]

# To understand the approach, look at the steps_csv output above,and consider 
# only the new part added in each step. The length of each new part is 1 more
# than the previous one, so we can arrange them into a triangle:
#
#           a
#          c b
#         e d c
#        c a e d
#       e b c a e
#      c d e b c a
#     a c c d e b c
#    d e a c c d e b
#   b e d e a c c d e
#  a c b e d e a c c d
# c e a c b e d e a c c
#
# Since the index from which each new part starts increases by 1 each time, and
# the new part is reversed before it's added, the sequence of letters along the
# right side of the triangle is the same as the overall sequence (including
# the initial seed); and within each of the triangle's rows, the finite sequence
# going right to left across the row is the same as part of the overall 
# sequence. 
#
# This means that to find the letter at index L + T_n - 1, where L is the
# length of the initial seed and T_n is the n'th triangular number, it suffices 
# to find the letter at index n - 1, which will be the same letter --- since 
# index L + T_n - 1 will be the last entry in the n'th row of the triangle, and 
# the sequence of letters along the right side of the triangle is the same as 
# the overall sequence. It's n - 1 rather than n because the overall sequence
# starts at index 0 but the triangular numbers start at index 1.
#
# Similarly, to find the character at index L + T_n - 1 - d, where 0 <= d < n,
# it suffices to find the letter at index n - 1 + d, which will be the same 
# letter. This is because the finite sequence going right to left across the 
# n'th row is the same as the part of the overall sequence going from index 
# n - 1 to index (n - 1) + n - 1 (inclusive). 

from collections.abc import Generator
import itertools as it
import math
import re
from solutions.python.lib.numth import inv_trig, trig

def parse(ip: str) -> tuple[str, int, int]:
    m = re.match(
        r'Seed: (\w+)\nPassword start: (\d+)\nPassword length: (\d+)', ip
    )

    if m is None:
        raise Exception('Failed to parse input')

    seed, start, length = m.groups()
    return seed, int(start), int(length)

def steps(seed: str, start: int, length: int) -> Generator[str]:
    required_seed_length = start + 1 + length

    for i in it.count():
        yield seed

        if len(seed) >= required_seed_length:
            break

        start = 2 * i
        stop = None if i == 0 else i - 1 # python slice syntax is evil!
        seed += seed[start:stop:-1]

def steps_csv(ip: str) -> str:
    seed, start, length = parse(ip)
    return '\n'.join(steps(seed, start, length))

def get_letter_at(seed: str, i: int) -> str:
    L = len(seed)

    if i < L:
        return seed[i]

    i0 = i - L
    #n = math.floor(inv_trig(i0)) + 1
    n = math.ceil(inv_trig(i0 + 1))
    T = trig(n)
    d = (T - 1) - i0
    j = n - 1 + d 
    return get_letter_at(seed, j)

def get_password(seed: str, start: int, length: int) -> str:
    start_index = start - 1
    
    return ''.join(
        get_letter_at(seed, i) 
        for i in range(start_index, start_index + length)
    )


def p1(ip: str) -> str:
    seed, start, length = parse(ip)
    return get_password(seed, start, length)

def p2(ip: str) -> str:
    seed, start, length = parse(ip)
    return get_password(seed, start + 100000000000000, length)