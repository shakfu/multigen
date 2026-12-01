"""C13: a field assigned from a float parameter is a float."""


class P:
    def __init__(self, x: float) -> None:
        self.x = x


def main() -> int:
    p: P = P(2.5)
    print(p.x)
    return 0


if __name__ == "__main__":
    main()
