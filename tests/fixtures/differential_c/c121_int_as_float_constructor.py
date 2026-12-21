"""C121: an int passed to a float constructor parameter is refused."""


class Acc:
    def __init__(self, v: float) -> None:
        self.v = v


def main() -> int:
    a: Acc = Acc(1)
    print(a.v)
    return 0


if __name__ == "__main__":
    main()
