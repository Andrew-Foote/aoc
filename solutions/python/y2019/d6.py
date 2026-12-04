# adapted from solution written in 2019

from collections import defaultdict

def parse(ip: str) -> list[tuple[str, str]]:
    data: list[tuple[str, str]] = []

    for line in ip.splitlines():
        obj1, obj2 = line.strip().split(')')
        data.append((obj1, obj2))

    return data

def p1(ip: str) -> int:
    data = parse(ip)
    direct_orbitee_map = {orbiter: orbitee for orbitee, orbiter in data}

    s = 0

    for orbitee, orbiter in data:
        s += 1

        while orbitee != 'COM':
            s += 1
            orbitee = direct_orbitee_map[orbitee]

    return s

def p2(ip: str) -> int:
    data = parse(ip)
    transfer_map: defaultdict[str, list[str]] = defaultdict(lambda: [])

    for orbitee, orbiter in data:
        transfer_map[orbiter].append(orbitee)

    for orbitee, orbiter in data:
        transfer_map[orbitee].append(orbiter)

    current_objects: list[str] = [transfer_map['YOU'][0]]
    transfer_count = 0
    visited_objects: set[str] = set()

    while 'SAN' not in current_objects:
        new_objects: list[str] = []

        for obj in current_objects:
            visited_objects.add(obj)
            
            new_objects.extend(
                new_obj for new_obj in transfer_map[obj] 
                if new_obj not in visited_objects
            )

        current_objects = new_objects
        transfer_count += 1

    return transfer_count - 1