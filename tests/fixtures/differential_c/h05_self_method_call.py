"""H5: a method calls another method on self."""


class C:
    def __init__(self, n: int) -> None:
        self.n = n

    def get(self) -> int:
        return self.n

    def twice(self) -> int:
        return self.get() * 2


def main() -> int:
    c: C = C(4)
    print(c.twice())
    return 0


if __name__ == "__main__":
    main()
