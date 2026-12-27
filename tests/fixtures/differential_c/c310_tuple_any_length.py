"""C310: refused: tuple[int, ...]."""


def f(t: tuple[int, ...]) -> int:
    return t[0]


def main() -> int:
    print(f((1, 2)))
    return 0


if __name__ == "__main__":
    main()
