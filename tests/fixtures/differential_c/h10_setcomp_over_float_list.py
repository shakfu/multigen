"""H10: a set comprehension over a list[float] keeps distinct floats."""


def main() -> int:
    xs: list[float] = [1.2, 1.7]
    s: set[float] = {x for x in xs}
    print(len(s))
    return 0


if __name__ == "__main__":
    main()
