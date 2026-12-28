"""C533: refused: an instance as a list index."""


class C:
    def __init__(self, x: int) -> None:
        self.x = x

    def __index__(self) -> int:
        return 1


def main() -> None:
    c = C(1)
    print([1, 2][c])


if __name__ == "__main__":
    main()
