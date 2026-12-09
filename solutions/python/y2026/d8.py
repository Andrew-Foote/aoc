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
abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc''')
    ])
]

from collections.abc import Generator
import itertools as it
import re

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

    for seed in steps(seed, start, length):
        pass

    return seed[start - 1:start - 1 + length]