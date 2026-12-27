"""C350: an override with other parameters is refused."""


class A:
    def f(self, x: int) -> int:
        return x


class B(A):
    def f(self, x: int, y: int = 2) -> int:
        return x + y


def main() -> None:
    a: A = B()
    print(a.f(1), B().f(1, 5))


if __name__ == "__main__":
    main()
