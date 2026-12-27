"""C351: a list[B] is not a list[A]: the function could append an A."""


class A:
    def __init__(self, n: int) -> None:
        self.n = n

    def f(self) -> int:
        return self.n


class B(A):
    def f(self) -> int:
        return self.n * 10


class C(A):
    def f(self) -> int:
        return self.n * 100


def total(xs: list[A]) -> int:
    return sum([x.f() for x in xs])


def main() -> None:
    bs = [B(1), B(2)]
    print(total(bs))


if __name__ == "__main__":
    main()
