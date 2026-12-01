"""S8: sorted() of a list."""


def main() -> int:
    xs: list[int] = [3, 1]
    ys: list[int] = sorted(xs)
    print(ys[0])
    return 0


if __name__ == "__main__":
    main()
