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
]

COLOURS = 'roygbv'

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
        next_state = COLOURS.index(waypoint)
        
        distance_to_next = (
            next_state - state if next_state > state
            else (6 - state) + next_state
        )

        distance_travelled += distance_to_next
        state = next_state

    return distance_travelled