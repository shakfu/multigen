"""C116: an int list literal passed to a list[float] parameter is refused."""


def mean(xs: list[float]) -> float:
    return sum(xs) / len(xs)


def main() -> int:
    print(mean([1, 2]))
    return 0


if __name__ == "__main__":
    main()
