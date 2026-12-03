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

def p2_dumb(ip: str) -> int:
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

def p2(ip: str) -> int:
    ip = ip.strip()
    
    # Since the robot starts at red, the way to make it travel the longest while
    # reds remain will be to make it go to red. Each new red takes 6 steps to
    # get to. So the distance travelled is 6 * (number of reds). Once we run out
    # of reds, we have to go from red to violet (distance 5). But then we can
    # just do violets again till we run out, so we travel 6 * 
    # (number of violets - 1). After the last violet we'll go to blue;
    # after the last blue we'll go to green; after the last green we'll go
    # to yellow;, after the last yellow we'll go to orange; after the last
    # orange we're done. Each transition between colours requires travelling 5
    # steps since it's going to the immediately earlier colour in the list.
    # So the overall formula is
    # 6 * (number of reds + [number of violets - 1] + ... + [number of oranges
    #  - 1]) + 5 * (number of colours other than red)
    # = 6 * (total number - num colours not red) + 5 * (num colours not red))
    # = 6 * (total number) + (-6 + 5) * (num colours not red) 
    # = 6 * (total number) - (num colurs not red)
    # = 6 * total number of waypoints - 5
    
    #return 6 * len(ip) - 5
    # Oh, but this doesn't work! That's because an input may not contain all
    # the colours! So we have to use the second to last formula.
    #return 6 * len(ip) - sum(1 for c in COLOURS if c in ip and c != 'r')    
    # nope, even that doesn't work because having colours missing also messes
    # with the transitions!
    #The sequence of colours we'll go to is red, then decreasing.

    state_seq = [0, *sorted([
        as_state(c) for c in COLOURS if c in ip and c != 'r'
    ], reverse=True)]

    transitions = [distance(ps, ns) for ps, ns in zip(state_seq, state_seq[1:])]

    return 6 * (len(ip) - (len(state_seq) - 1)) + sum(transitions)

    