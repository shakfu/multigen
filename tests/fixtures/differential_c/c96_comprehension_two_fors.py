"""C96: a comprehension with two for clauses."""


def main() -> int:
    xs: list[int] = [x * y for x in range(3) for y in range(3)]
    print(len(xs), xs)
    return 0


if __name__ == "__main__":
    main()
