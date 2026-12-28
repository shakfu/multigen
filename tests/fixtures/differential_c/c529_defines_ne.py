"""C529: refused: a __ne__() that differs from __eq__()."""


class S:
    def __init__(self) -> None:
        self.xs: list[int] = []

    def __lshift__(self, v: int) -> "S":
        self.xs.append(v)
        return self

    def __ne__(self, o: object) -> bool:
        return True

    def __hash__(self) -> int:
        return 1


def main() -> None:
    s = S()
    s << 1 << 2 << 3
    print(len(s.xs), s != s)


if __name__ == "__main__":
    main()
