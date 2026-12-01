"""M6: a free function without '_' in its name and a struct parameter named self."""


class P:
    def __init__(self, x: int) -> None:
        self.x = x


def getx(self: P) -> int:
    return self.x


def main() -> int:
    p: P = P(3)
    print(getx(p))
    return 0


if __name__ == "__main__":
    main()
