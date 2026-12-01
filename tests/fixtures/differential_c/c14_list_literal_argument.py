"""C14: a list literal passed as an argument."""


def total(xs: list[int]) -> int:
    t: int = 0
    for x in xs:
        t += x
    return t


def main() -> int:
    print(total([1, 2, 3]))
    return 0


if __name__ == "__main__":
    main()
