"""C118: an int in a nested list literal passed to list[list[float]] is refused."""


def first(m: list[list[float]]) -> float:
    return m[0][0]


def main() -> int:
    print(first([[1.5], [2]]))
    return 0


if __name__ == "__main__":
    main()
