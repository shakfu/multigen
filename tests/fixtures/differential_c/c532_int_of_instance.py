"""C532: refused: int() of a class without __int__()."""


class V:
    def __init__(self, x: int) -> None:
        self.x = x


def main() -> None:
    print(int(V(1)), abs(V(2)))


if __name__ == "__main__":
    main()
