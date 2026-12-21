"""C130: a list[int] variable passed to a list[float] parameter is refused."""


def first(xs: list[float]) -> float:
    return xs[0]


def main() -> int:
    a: list[int] = [1, 2]
    print(first(a))
    return 0


if __name__ == "__main__":
    main()
