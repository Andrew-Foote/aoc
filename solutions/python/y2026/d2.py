test_inputs = [
    ('example1', 'obbvb', [
        ('p1', 16),
    ]),
    ('example2', 'roygbv', [
        ('p1', 11),
    ]),
    ('example3', 'vbgyor', [
        ('p1', 30),
    ]),
    ('example4', 'vvvvvv', [
        ('p1', 35),
    ]),
    ('example5', 'rybryb', [
        ('p2', 32),
    ]),
    ('example6', 'vrvbvg', [
        ('p2', 33),
    ]),
    ('example7', 'groovyyoyo', [
        ('p2', 55),
    ]),
    ('example8', 'roygbvroygbvroygbv', [
        ('p2', 103),
    ])
]

from collections import Counter

COLOURS = 'roygbv'

def as_state(waypoint: str) -> int:
    return COLOURS.index(waypoint)

def p1(ip: str) -> int:
    # The robot's state can be represented by an integer from 0 to 5 inclusive,
    # corresponding to the colour of the waypoint it's currently at: 0 = red,
    # 1 = orange, 2 = yellow, 3 = green, 4 = blue, 5 = violet.
    #
    # The waypoint the robot needs to travel to next can likewise be mapped to
    # an integer. The distance the robot needs to go will just be (next state
    # - current state) if the next state is greater, or (6 - current state) + 
    # next state if the next state is smaller (because then we have to start a
    # new cycle).

    state = 0
    distance_travelled = 0

    for waypoint in ip.strip():
        next_state = as_state(waypoint)
        
        distance_to_next = (
            next_state - state if next_state > state
            else (6 - state) + next_state
        )

        distance_travelled += distance_to_next
        state = next_state

    return distance_travelled

def distance(prev_state: int, next_state: int) -> int:
    return (
        next_state - prev_state if next_state > prev_state 
        else (6 - prev_state) + next_state
    )

def p2(ip: str) -> int:
    state = 0
    remaining_letters = Counter(ip.strip())
    distance_travelled = 0

    while remaining_letters:
        chosen_letter = max(
            remaining_letters.keys(), 
            key=lambda waypoint: distance(state, as_state(waypoint))
        )

        remaining_letters[chosen_letter] -= 1

        if remaining_letters[chosen_letter] <= 0:
            del remaining_letters[chosen_letter]

        next_state = as_state(chosen_letter)
        distance_travelled += distance(state, next_state)
        state = next_state

    return distance_travelled
