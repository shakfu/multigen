"""C286: a tuple key that prints is refused: C computes the first elements of all keys, then the second."""


def loud(n: int) -> int:
    print("key", n)
    return n


def main() -> None:
    xs: list[int] = [2, 1]
    xs.sort(key=lambda x: (loud(x), loud(-x)))
    print(xs)


if __name__ == "__main__":
    main()
