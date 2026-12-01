"""C2: a name local to one function does not leak its declaration or type into another."""


def f() -> int:
    x: float = 2.5
    return 0


def g(n: int) -> int:
    x = n
    print(x)
    return 0


def main() -> int:
    g(3)
    return 0


if __name__ == "__main__":
    main()
