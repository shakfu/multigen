"""C631: calls that change a shared variable run in Python's order."""

from typing import Callable


def main() -> None:
    n = 0

    def tick() -> int:
        nonlocal n
        n += 1
        return n

    print(tick() - tick(), [tick(), tick()], {tick(): tick()}, tick() if tick() > 2 else 0)
    print(n + tick(), tick() + n)
    f: Callable[[], int] = tick
    print(f() - f(), max(f(), f()), (f(), n), f"{f()} {n} {f()}")
    xs = [f() for _ in range(3) if f() % 2]
    print(xs, n)
    a = [0] * 40
    a[f()] = f()
    print(a.index(max(a)), max(a), n)
    print(n, f(), n)


main()
