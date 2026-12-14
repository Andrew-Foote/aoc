from solutions.python.y2019.intcode import parse, run

def p1(ip: str) -> int:
    mem = parse(ip)
    tiles: dict[tuple[int, int], int] = {}
    state: list[int] = []

    def writer(value: int) -> None:
        if len(state) < 3:
            state.append(value)
        else:
            x, y, tile_id = state
            tiles[x, y] = tile_id
            state.clear()

    run(mem, writer=writer)
    return len(tiles)