import math

G = 2.5


class Box:
    def __init__(self, v: float) -> None:
        self.v = v


def g(v: float) -> float:
    return v / 4 + v * 0.5


def f21(x: float, y: float, n: int) -> float:
    z: float = 1 if 1.5 < 1.5 else x
    print(0.5 < z)
    return g((n + 2))


def f25(x: float, y: float, n: int) -> float:
    return math.sqrt(abs(x))


def f27(x: float, y: float, n: int) -> float:
    z: float = 0.5 / 3
    z -= 0 * z
    print(f"{(1 + (-x)):.3f}")
    print(int(float((-3))))
    return 0.5 * abs(1)


def f28(x: float, y: float, n: int) -> float:
    return (x) ** 1 / (y * y)


def f31(x: float, y: float, n: int) -> float:
    print((math.sqrt(abs(y)) * n))
    print(int(((1 % 3) - G)))
    return (3) ** 3


def f33(x: float, y: float, n: int) -> float:
    x *= G / -2.5
    h = Box(2)
    return g(1.5)


def f35(x: float, y: float, n: int) -> float:
    z: float = float(0)
    z *= (z) ** 2
    x *= x / y
    return float((z * 1.5))


def f38(x: float, y: float, n: int) -> float:
    z = 1.5 / 2
    z -= abs(1)
    print(-2.5)
    if abs(2):
        print("t")
    return 1.5 / (G - y)


def main(n: int) -> None:
    try:
        print(f21(0.5, -7, 1) / 3)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f21(-n, -7, 3) * 1.5)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f21(0, -1, 1))
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f"{f21(-7, n * 5, 3):.4f}")
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f21(-7, 3, 0))
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f"{f21(3, n * 5, -3):.4f}")
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f"{f25(0, -1.25, -1):.4f}")
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f25(100, 100, 2) / 3)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f25(0.5, 1, 0) * 1.5)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f"{f25(n * 5, 3, -2):.4f}")
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f"{f25(3, 100, 2):.4f}")
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f25(2, 1, -2))
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f27(-1, -1, -3) * 1.5)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f27(n, 1, 2) * 1.5)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f27(1, n, 3))
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f"{f27(n * 5, -n, 2):.4f}")
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f"{f27(0, 3, 2):.4f}")
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f27(3, 1, -1) / 3)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f28(n * 5, 100, -2))
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f28(n, 3, 3) / 3)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f28(0, 2, -1) * 1.5)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f28(2, -1.25, -1))
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f"{f28(-7, 3, 3):.4f}")
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f28(n * 5, -7, 3) / 3)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f31(-7, n, -2) / 3)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f31(-n, 0, 0) / 3)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f"{f31(-7, 2, -1):.4f}")
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f31(0.5, -n, -1) * 1.5)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f31(100, -7, -3) / 3)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f"{f31(n * 5, -7, -2):.4f}")
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f33(0.5, 1, -3) / 3)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f"{f33(-n, 2, 2):.4f}")
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f33(n, n, -2))
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f33(-n, -1.25, -1) / 3)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f33(n, 0, 1) / 3)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f33(-7, 1, 1) / 3)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f"{f35(n, 0, -2):.4f}")
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f35(0, n * 5, 0) / 3)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f"{f35(1, -n, -3):.4f}")
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f35(100, n, 0) * 1.5)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f35(n * 5, n, 3) * 1.5)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f35(-n, n, 1))
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f"{f38(n * 5, 2, -3):.4f}")
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f38(-n, 1, 2))
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f"{f38(-n, -7, 0):.4f}")
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f38(0, -1, -2) / 3)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f"{f38(-n, n, 2):.4f}")
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")
    try:
        print(f38(-1, 0, -2) / 3)
    except ZeroDivisionError:
        print("zero")
    except ValueError:
        print("value")


for n in (0, 3, -4):
    main(n)
