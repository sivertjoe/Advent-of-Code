import sys
import time as clock

from z3 import Or, Real, Solver, sat

def build(lines):
    solver, positions = Solver(), {}

    def pos(name):
        if name not in positions:
            positions[name] = (Real(name + "_x"), Real(name + "_y"))
        return positions[name]

    for line in lines:
        match line.replace(",", " ").split():
            case [n, "is", "at", ax, ay]:
                x, y = pos(n)
                solver.add(x == int(ax), y == int(ay))
            case [n, "is", "between", a, "and", b]:
                (x, y), (ax, ay), (bx, by) = pos(n), pos(a), pos(b)
                solver.add(2 * x == ax + bx, 2 * y == ay + by)
            case [n, "is", dx, dy, "from", o]:
                (x, y), (ox, oy) = pos(n), pos(o)
                solver.add(x == ox + int(dx), y == oy + int(dy))
    return solver, pos


def solve(lines, name):
    solver, pos = build(lines)
    assert solver.check() == sat
    x, y = pos(name)
    model = solver.model()
    vx, vy = model[x], model[y]

    return f"{vx},{vy}"



def time(task, f):
    t = clock.perf_counter()
    res = f()
    ms = int((clock.perf_counter() - t) * 1000)
    print(f"({ms}ms)\t{task}: {res}")


if __name__ == "__main__":
    lines = open(sys.argv[1] if len(sys.argv) > 1 else "input").read().splitlines()
    time("Task one", lambda: solve(lines, "SHOVEL"))
    time("Task two", lambda: solve(lines, "X"))
