"""C386: module variables and class attributes that use each other."""

import math

WORDS = "a b c".split()
R2 = math.sqrt(2.0)
N = len(WORDS)
UP = "abc".upper()
FLAG = N > 2
MSG = f"{N} words"
SORTED = sorted(WORDS)
HALF = N / 2


class Config:
    limit = N
    names: list[str] = []

    def __init__(self) -> None:
        self.n = N


CFG = Config()


def show() -> None:
    print(WORDS, N, UP, FLAG, MSG, SORTED, HALF, CFG.n, Config.limit)
    print(R2 > 1.41)


def main() -> None:
    show()


if __name__ == "__main__":
    main()
