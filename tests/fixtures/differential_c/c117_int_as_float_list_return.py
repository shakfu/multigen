"""C117: an int list literal returned from a function declared list[float] is refused."""


def make() -> list[float]:
    return [1, 2]


def main() -> int:
    xs: list[float] = make()
    print(xs[0])
    return 0


if __name__ == "__main__":
    main()
