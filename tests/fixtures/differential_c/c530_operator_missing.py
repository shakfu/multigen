"""C530: refused: an operator that the class does not define."""


class V:
    def __init__(self, x: int) -> None:
        self.x = x


def main() -> None:
    print((V(1) + V(2)).x)


if __name__ == "__main__":
    main()
