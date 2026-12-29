import math
from dataclasses import dataclass
from math import sqrt

G = 9.81


@dataclass
class P:
    x: float
    y: float = 0

    def dist(self, other: "P") -> float:
        return math.sqrt((self.x - other.x) ** 2 + (self.y - other.y) ** 2)

    def scale(self, k: float) -> "P":
        return P(self.x * 1.5, self.y / k)


class Circle:
    unit: float = 1

    def __init__(self, r: float, name: str = "c") -> None:
        self.r = r
        self.name = name
        self.total: float = 0

    def area(self) -> float:
        return math.pi * self.r**2

    def add(self, d: float) -> None:
        self.total += d * 0.5

    @property
    def half(self) -> float:
        return self.r / 2


def human(size: float) -> str:
    for unit in ("B", "KB", "MB"):
        if size < 1024:
            return f"{size:.1f} {unit}"
        size /= 1024
    return f"{size:.1f} GB"


def fall(t: float) -> float:
    return G * t * t / 2


def hyp(a: float, b: float) -> float:
    return sqrt(a * a + b * b)


def clamp(x: float, lo: float, hi: float) -> bool:
    if x < lo:
        return False
    return not x > hi


def mean(xs: list[int]) -> float:
    if not xs:
        return 0
    return sum(xs) / len(xs)


def ratio(a: int, b: int) -> float:
    return a / b if b else 0


def chain(x: float) -> float:
    y: float = x
    z = y
    return human_part(z)


def human_part(v: float) -> float:
    return v * 1.25


def main() -> None:
    n = 3
    print(P(3, 4).dist(P(0, 0)), P(1.5, 2).dist(P(n, n)), f"{P(1, 2).scale(2).y:.2f}")
    c = Circle(2)
    c.add(3)
    c.add(-1)
    print(c.area(), c.half, f"{c.total:.2f}", c.unit * 2.5)
    print(human(5), human(123456), human(10**12), human(2.5))
    print(fall(3), fall(0), hyp(3, 4), hyp(n, 1.5), clamp(n, 0, 5), clamp(7, 0, 5.5))
    print(f"{mean([]):.2f} {mean([1, 2]):.2f} {ratio(1, 0):.3f} {ratio(1, 3):.3f}", mean([4]) > 3)
    print(chain(4), chain(n * 2))


main()
