"""M2: a local assigned from a float attribute is a float."""


class C:
    def __init__(self, a: float) -> None:
        self.a: float = a


def main() -> int:
    c: C = C(2.5)
    y = c.a
    print(y)
    return 0


if __name__ == "__main__":
    main()
