"""H9: a list comprehension over a list[float] reads floats."""


def main() -> int:
    xs: list[float] = [1.5, 2.5]
    ys: list[float] = [x * 2.0 for x in xs]
    print(ys[0])
    return 0


if __name__ == "__main__":
    main()
