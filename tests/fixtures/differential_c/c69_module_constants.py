"""C69: module-level constants: folded initializers, shadowing, use in methods, C macro names."""

BASE: int = 10
SCALE: int = BASE * 3 + 2
SHIFTED: int = 1 << 40
LOWEST: int = -9223372036854775807 - 1
HALF: float = BASE / 4
NEG: float = -2.5e-3
GREETING: str = "hi"
FULL: str = GREETING + ", " + "w\u00f6rld\n"
ENABLED: bool = not False
MIXED: int = True + 2
EOF: int = 7
FLOORED: int = -7 // 2


class Counter:
    def __init__(self) -> None:
        self.n = BASE

    def bump(self) -> int:
        self.n += SCALE
        return self.n


def shadow() -> int:
    BASE = 3
    return BASE + 1


def uses(n: int) -> str:
    if ENABLED and n > BASE:
        return FULL
    return GREETING


def param(SCALE: int) -> int:
    return SCALE + 1


def main() -> int:
    print(BASE, SCALE, SHIFTED, LOWEST, HALF, NEG)
    print(FULL, end="")
    print(ENABLED, MIXED, EOF, FLOORED)
    c: Counter = Counter()
    print(c.bump(), c.bump())
    print(shadow(), BASE, uses(11), uses(1), param(5))
    return 0


if __name__ == "__main__":
    main()
