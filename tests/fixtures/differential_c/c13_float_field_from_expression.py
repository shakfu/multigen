"""C13: a field computed from a float parameter is a float."""


class P:
    def __init__(self, x: float) -> None:
        self.x = x * 2


def main() -> int:
    p: P = P(1.25)
    print(p.x)
    return 0


if __name__ == "__main__":
    main()
