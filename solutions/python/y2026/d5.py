test_inputs = [
    ('example1', '[9] [*9] [/2] [1->9] [oct] [bksp]', [
        ('p1', 4268)
    ])
]

from collections.abc import Generator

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

def next_numbers(buttons: list[str], current: int) -> Generator[int]:
    for button in buttons:
        yield press(button, current)

def p1(ip: str) -> int:
    buttons = [btn.lstrip('[').rstrip(']') for btn in ip.split()]
    reachable = {0}

    for _ in range(3):
        nexts: set[int] = set()

        for current in reachable:
            nexts.update(next_numbers(buttons, current))

        reachable |= nexts

    return sum(reachable)