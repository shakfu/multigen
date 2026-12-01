"""H11: growth of a list parameter inside a method reaches the caller."""


class C:
    def __init__(self, n: int) -> None:
        self.n = n

    def fill(self, xs: list[int]) -> None:
        xs.append(self.n)


def main() -> int:
    c: C = C(5)
    ys: list[int] = []
    c.fill(ys)
    print(len(ys))
    return 0


if __name__ == "__main__":
    main()
