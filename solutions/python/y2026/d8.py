test_inputs = [
    ('example1', '''\
Seed: abcde
Password start: 60
Password length: 8''', [
        ('p1', 'dceacbed'),
#         ('steps_csv', '''\
# abcde
# abcdea
# abcdeacb
# abcdeacbedc
# abcdeacbedccaed
# abcdeacbedccaedebcae
# abcdeacbedccaedebcaecdebca
# abcdeacbedccaedebcaecdebcaaccdebc
# abcdeacbedccaedebcaecdebcaaccdebcdeaccdeb
# abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccde
# abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccd
# abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc'''),
        # ('p2', 'edebcaac')
    ])
]

# consider the new characters added in each step and the triangular numbers:
#
# 1)  a [indices 5 to 5 incl] T_1 = 1 ; +5 = 6
# 2)  cb [indices 6 to 7 incl] T_2 = 3 ; +5 = 8
# 3)  edc [indices 8 to 10 incl] T_3 = 6 ; +5 = 11
# 4)  caed [indices 11 to 14 incl] T_4 = 10 ; +5 = 15
# 5)  ebcae [indices 15 to 19 incl] T_5 = 15 ; +5 = 20
# 6)  cdebca [indices 20 to 25 incl] T_6 = 21 ; +5 = 26
# 7)  accdebc [indices 26 to 32 incl] T_7 = 28 ; +5 = 33
# 8)  deaccdeb [indices 33 to 40 incl] T_8 = 36 ; +5 = 41
# 9)  bedeaccde [indices 41 to 49 incl] T_9 = 45 ; +5 = 50
# 10) acbedeaccd [indices 50 to 59 incl] T_10 = 55 ; +5 = 60
# 11) ceacbedeacc [indices 60 to 70 incl] T_11 = 66 ; +5 = 71
#
# so at step n, we are adding n new chars, the indices of the new chars
# will be to T_n - n + 5 to T_n + 4 inclusive
#  so if we're given an index i, to find what step it'll be added in, we need
# the unique n such that T_n - n + 5 <= i < T_n + 5, equiv
#  T_n - n <= i - 5 < T_n, i.e. the n of the smallest triangular number
# directly greater than i - 5
# then, we can compute T_n + 4 to get the last index; if i is exactly T_n + 4,
#   equivalently i - 5 = T_n - 1, then the char is the same as the one at
#     index n - 1
# otherwise, we have to compute the diff d = (T_n + 4) - i = T_n - 1 - (i - 5),
#   and then the char is the same as the one at index n - 1 + d

# and the char at index T_n + 4 is just the char at index n - 1

# so let's calculate the letter at index 59
# 59 - len(seed) = 54
# we want a triangle number T_n such that T
# greater triangle number = 55 = T_10
# 

# what's going wrong with i = 60?
# i = 60 ; i - 5 = 55 ; smallest trig number dir. greater = T_11 = 66 ;
# 66 - 1 - 55 = 65 - 55 = 10, char is the same as one at 10

from collections.abc import Generator
import functools as ft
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

def p1(ip: str) -> str:
    seed, start, length = parse(ip)

    for modified_seed in steps(seed, start, length):
        pass

    result = modified_seed[start - 1:start - 1 + length]
    print(
        f'password indices are {start - 1} to {start - 2 + length} inclusive'
    )
    print(f'password value is {result}')

    password_indices = range(start - 1, start - 1 + length)
    password: list[str] = []

    # @ft.cache
    def get_letter_at(index: int, indent=0) -> str:
        print(' ' * indent + f'calculating letter at {index}')

        if index < len(seed):
            print(' ' * indent + f'it is {seed[index]}')
            return seed[index]

        triangle_index = index - len(seed)
        triangle_row_index = math.floor(inv_trig(triangle_index)) + 1
        triangle_last_index = trig(triangle_row_index) - 1
        diff = triangle_last_index - triangle_index
        equivalent_index = triangle_row_index + diff - 1
        print(' ' * indent + f'{triangle_row_index=}, {triangle_last_index=}, {diff=}')
        return get_letter_at(equivalent_index, indent=indent + 1)        

    for password_index in password_indices:
        password.append(get_letter_at(password_index))

    return ''.join(password)

# so this can't work, as it will require a string of at least length
# 100,000,000,000,000, which will take up 100 TB if it's just one byte per
# character
def p2_naive(ip: str) -> str:
    seed, start, length = parse(ip)
    increment = 100000000000000
    start += increment

    for seed in steps(seed, start, length):
        pass

    return seed[start - 1:start - 1 + length]

def p2(ip: str) -> str:
    seed, start, length = parse(ip)
    start += 100000000000000

    # the first index is start - 1, because the password starts at the 
    # (start)'th letter and the index of that letter will be start - 1
    password_indices = range(start - 1, start - 1 + length)
    password: list[str] = []

    # @ft.cache
    def get_letter_at(index: int) -> str:
        print(f'calculating letter at {index}')

        if index < len(seed):
            return seed[index]

        triangle_index = index - len(seed)
        triangle_row_index = math.floor(inv_trig(triangle_index)) + 1
        triangle_last_index = trig(triangle_row_index) - 1
        diff = triangle_last_index - triangle_index
        equivalent_index = triangle_row_index + diff - 1
        return get_letter_at(equivalent_index)        

    for password_index in password_indices:
        password.append(get_letter_at(password_index))

    return ''.join(password)
