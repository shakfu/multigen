"""C383: module variables made by calls, in the order of the source."""

from __future__ import annotations

import math


class P:
    count = 0

    def __init__(self, x: int) -> None:
        self.x = x
        P.count += 1


def build(n: int) -> list[int]:
    return [i * i for i in range(n)]


SIZE = 4
SQ = build(SIZE)
ORIGIN = P(7)
N = len(SQ)
R = math.sqrt(16.0)
cur: P | None = None


def main() -> None:
    global cur
    print(SQ, ORIGIN.x, N, R, P.count, cur is None)
    cur = P(3)
    print(cur.x, P.count)


if __name__ == "__main__":
    main()
