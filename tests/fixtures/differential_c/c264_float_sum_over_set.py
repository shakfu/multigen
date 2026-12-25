"""C264: a float sum depends on the order its terms are added in."""


def main() -> int:
    s: set[float] = {0.1, 1e16, 0.7, -1e16}
    print(sum(x for x in s))
    return 0


if __name__ == "__main__":
    main()
