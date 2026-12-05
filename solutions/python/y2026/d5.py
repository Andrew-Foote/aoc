test_inputs = [
    ('example1', '[9] [*9] [/2] [1->9] [oct] [bksp]', [
        ('p1', 4268),
        ('p2', 35332647),
    ])
]

from collections.abc import Generator

def parse(ip: str) -> list[str]:
    return [btn.lstrip('[').rstrip(']') for btn in ip.split()]

def press(btn: str, value: int) -> int:
    if btn == 'bksp':
        return value // 10
    elif btn == 'oct':
        return int(oct(value)[2:])
    elif '->' in btn:
        in_, out = btn.split('->')
        return int(str(value).replace(in_, out))
    elif btn[0] == '/':
        divisor = int(btn[1:])
        return value // divisor
    elif btn[0] == '*':
        multiplier = int(btn[1:])
        return value * multiplier
    else:
        if value == 0:
            return int(btn)
        else:
            return int(str(value) + btn)

def modulated_press(btn: str, value: int) -> int:
    after = press(btn, value)
    return after if after <= 9999 else value

def next_numbers(buttons: list[str], current: int) -> Generator[int]:
    for button in buttons:
        yield modulated_press(button, current)

def p1(ip: str) -> int:
    buttons = parse(ip)
    reachable = {0}

    for _ in range(3):
        nexts: set[int] = set()

        for current in reachable:
            nexts.update(next_numbers(buttons, current))

        reachable |= nexts

    return sum(reachable)

def p2(ip: str) -> int:
    buttons = parse(ip)
    reachable = {0}

    while True:
        nexts: set[int] = set()

        for current in reachable:
            nexts.update(next_numbers(buttons, current))

        if nexts.issubset(reachable):
            break

        reachable |= nexts

    return sum(reachable)
