"""M1: // and % on an int attribute follow Python's sign rules."""


class C:
    def __init__(self, a: int) -> None:
        self.a = a


def main() -> int:
    c: C = C(-7)
    print(c.a % 3)
    print(c.a // 2)
    return 0


if __name__ == "__main__":
    main()
