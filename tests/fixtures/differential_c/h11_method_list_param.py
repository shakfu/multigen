"""H11: a method parameter annotated list[int] is mapped to a C type."""


class C:
    def __init__(self, n: int) -> None:
        self.n = n

    def add(self, xs: list[int]) -> int:
        return self.n


def main() -> int:
    c: C = C(1)
    ys: list[int] = [1]
    print(c.add(ys))
    return 0


if __name__ == "__main__":
    main()
