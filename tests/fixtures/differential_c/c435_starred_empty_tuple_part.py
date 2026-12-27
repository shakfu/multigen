"""C435: refused: a starred target that takes no element of a tuple, so its list has no type."""


def f() -> tuple[int, int]:
    return 1, 2


def main() -> None:
    a, b, *c = f()
    print(a, b, c)


main()
