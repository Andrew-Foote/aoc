from solutions.python.lib.grid2 import Point, Rect, Vec
from solutions.python.y2019.intcode import parse, run

def p1(ip: str) -> int:
    mem = parse(ip)
    white_panels: set[Point] = set()
    robot_pos = Point(0, 0)
    robot_dir = Vec(0, -1)
    expecting_direction = False
    panels_painted = set()

    def robot_input() -> int:
        return int(robot_pos in white_panels)

    def robot_output(v: int) -> None:
        nonlocal robot_pos
        nonlocal robot_dir
        nonlocal expecting_direction

        if expecting_direction:
            match v:
                case 0:
                    robot_dir = robot_dir.rot_anticlockwise()
                case 1:
                    robot_dir = robot_dir.rot_clockwise()
                case _:
                    assert False

            expecting_direction = False
            robot_pos += robot_dir
        else:
            match v:
                case 0:
                    white_panels.remove(robot_pos)
                case 1:
                    white_panels.add(robot_pos)
                case _:
                    assert False

            panels_painted.add(robot_pos)
            expecting_direction = True

    run(mem, robot_input, robot_output)
    return len(panels_painted)

def p2(ip: str) -> str:
    mem = parse(ip)
    robot_pos = Point(0, 0)
    white_panels: set[Point] = {robot_pos}
    robot_dir = Vec(0, -1)
    expecting_direction = False

    def robot_input() -> int:
        return int(robot_pos in white_panels)

    def robot_output(v: int) -> None:
        nonlocal robot_pos
        nonlocal robot_dir
        nonlocal expecting_direction

        if expecting_direction:
            match v:
                case 0:
                    robot_dir = robot_dir.rot_anticlockwise()
                case 1:
                    robot_dir = robot_dir.rot_clockwise()
                case _:
                    assert False

            expecting_direction = False
            robot_pos += robot_dir
        else:
            match v:
                case 0:
                    white_panels.discard(robot_pos)
                case 1:
                    white_panels.add(robot_pos)
                case _:
                    assert False

            expecting_direction = True

    run(mem, robot_input, robot_output)
    rect = Rect.bounding(white_panels)
    return rect.picture(lambda p: '#' if p in white_panels else ' ')
