"""C378: assigning through a subclass would make a second attribute."""


class A:
    n: int = 0


class B(A):
    pass


def main() -> None:
    B.n = 5
    print(A.n, B.n)


if __name__ == "__main__":
    main()
