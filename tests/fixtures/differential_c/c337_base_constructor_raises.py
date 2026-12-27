"""C337: an exception in a constructor, before and after the base's has run."""


class A:
    def __init__(self, n: int) -> None:
        self.xs: list[int] = [n, n]
        if n < 0:
            raise ValueError("neg")


class B(A):
    def __init__(self, n: int) -> None:
        super().__init__(n)
        self.s: str = str(n) + "xyz"
        if n > 5:
            raise ValueError("big")


def main() -> None:
    for i in [-1, 2, 9]:
        try:
            b = B(i)
            print(b.s, b.xs)
        except ValueError as e:
            print("bad", e)


if __name__ == "__main__":
    main()
