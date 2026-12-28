"""C635: random operations on closures."""

from typing import Callable, Optional

F = Callable[[int], int]
fuel = 400


def burn() -> None:
    global fuel
    fuel -= 1
    if fuel <= 0:
        raise RuntimeError("fuel")


def twice(f: F) -> F:
    def inner(x: int) -> int:
        burn()
        return f(f(x)) % 1009

    return inner


def compose(f: F, g: F) -> F:
    return lambda x: g(f(x)) % 1009


def counter(start: int) -> tuple[F, Callable[[], int]]:
    value = start

    def add(n: int) -> int:
        nonlocal value
        value = (value + n) % 1009
        return value

    return add, lambda: value


def dec(x: int) -> int:
    return x - 1


def neg(x: int) -> int:
    return -x


class Box:
    def __init__(self, v: int) -> None:
        self.v = v
        self.f: F = dec
        self.opt: Optional[F] = None
        self.hooks: list[F] = []

    def add(self, x: int) -> int:
        self.v = (self.v + x) % 1009
        return self.v

    def peek(self, x: int) -> int:
        return self.v * x % 1009

    def arm(self, k: int) -> None:
        self.hooks.append(lambda x: self.v + x * k)

        def hook(x: int) -> int:
            burn()
            self.v += 1
            return self.f(x) % 1009

        self.hooks.append(hook)

    def fire(self, x: int) -> int:
        for h in list(self.hooks):
            x = h(x) % 1009
        return x if self.opt is None else self.opt(x)


def run(x0: int, b1: Box, b2: Box, fs: list[F], table: dict[str, F]) -> int:
    log: list[int] = []
    x1 = 5
    x2 = 0
    x3 = 2
    add, get = counter(x0)
    print(dec in fs, fs[0] == fs[-1], b1.opt is None)
    print(sorted([3, -1, 2], key=lambda z: z * x3))
    b2.opt = add
    print(len(fs), b1.add(b2.v))
    print(x3, add(len(log)))

    def f4(a5: int) -> int:
        burn()
        nonlocal x0
        x0 -= b1.v
        return add((x2 - 2)) % 1009

    if len(fs) > 6:
        del fs[1]
        fs.pop()

    def f6(a7: int) -> int:
        burn()
        nonlocal x1, x3
        x2 = a7 + 1
        x2 = add(a7)
        if x1 <= b1.v:
            x1 = b2.v
            x2 = sum(map(b1.f, [1, f4(1)])) % 1009
        return (x1 if b1.v == b1.v else x2) % 1009

    print(sorted([3, -1, 2], key=lambda z: z * x3))
    fs.append(lambda p8: x3 % 1009)
    for i9 in range(1):
        fs.append(lambda q, i9=i9: q * i9)
        print(((x2 + x3) if (0 - x1) <= (i9 if x3 <= x0 else x2) else 1), b2.fire((2 if 0 != x3 else i9)))
    print(log[-5:], get(), x0, x1, x2, x3)
    return x3 % 1009


def main() -> None:
    global fuel
    b1 = Box(1)
    b2 = Box(2)
    fs: list[F] = [dec]
    table: dict[str, F] = {"k": neg, "j": abs}
    for i in range(3):
        fuel = 400
        try:
            print(run(i, b1, b2, fs, table))
        except RuntimeError as e:
            print("stop", e)
    print(b1.v, b2.v, len(fs), len(b1.hooks))


main()
