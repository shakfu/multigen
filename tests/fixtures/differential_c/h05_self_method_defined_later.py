"""H5: a method calls a method of the same class defined after it."""


class C:
    def __init__(self, n: int) -> None:
        self.n = n

    def twice(self) -> int:
        return self.get() * 2

    def get(self) -> int:
        return self.n


def main() -> int:
    c: C = C(4)
    print(c.twice())
    return 0


if __name__ == "__main__":
    main()
