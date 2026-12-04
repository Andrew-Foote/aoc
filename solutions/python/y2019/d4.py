# adapted from solution written in 2019

from collections.abc import Generator

def parse(ip: str) -> range:
    lb, ub = ip.split('-')
    return range(int(lb), int(ub) + 1)

def digits(n: int) -> Generator[int]:
    while n > 0:
        yield n % 10
        n //= 10

def p1(ip: str) -> int:
    count = 0

    for i in parse(ip):
        d = list(digits(i))
        dp = list(zip(d, d[1:]))
        has_dup = False
        is_sorted = True

        for d1, d2 in dp:
            if d1 < d2:
                is_sorted = False
            elif d1 == d2:
                has_dup = True

        if has_dup and is_sorted:
            count += 1

    return count

def repeat_counts(ls: list[int]) -> dict[int, int]:
    result = {}
    cur_i = 0
    count = 1

    for nxt_i, nxt in enumerate(ls[1:], start=1):
        if nxt == ls[cur_i]:
            count += 1
        else:
            result[cur_i] = count
            cur_i = nxt_i
            count = 1

    result[cur_i] = count
    return result

def p2(ip: str) -> int:
    count = 0

    for i in parse(ip):
        d = list(digits(i))

        if all(d1 >= d2 for d1, d2 in zip(d, d[1:])):
            if any(c == 2 for i, c in repeat_counts(d).items()):
                count += 1

    return count