"""C133: float slots accept float values: division, float(), math, fields, calls, literals."""

import math
from dataclasses import dataclass


@dataclass
class Pt:
    x: float
    y: float


class Acc:
    def __init__(self, v: float) -> None:
        self.v = v

    def get(self) -> float:
        return self.v


def scale(xs: list[float], k: float) -> list[float]:
    return [v * k for v in xs]


def main() -> int:
    n: int = 7
    a: float = n / 2
    b: float = float(n)
    c: float = math.sqrt(2.0)
    d: float = -1.5
    e: float = abs(-2.5)
    f: float = max(1.5, 2.5)
    xs: list[float] = [0.5, 1.5]
    g: float = xs[0]
    total: float = 0.0
    for v in xs:
        total += v
    acc: Acc = Acc(3.5)
    h: float = acc.get()
    i: float = later(4)
    j: float = sum(xs)
    ys: list[float] = scale(xs, 2.0)
    m: dict[str, float] = {"a": 1.0}
    m["a"] = m["a"] + 1.0
    p: Pt = Pt(1.0, float(n))
    k: float = 1e3
    xs.append(2.5)
    s: set[float] = {0.5}
    s.add(1.5)
    print(a, b, c, d, e, f, g, total, h, i, j, ys[1], m["a"], p.y, k, len(xs), len(s))
    return 0


def later(q: int) -> float:
    return q * 0.5


if __name__ == "__main__":
    main()
