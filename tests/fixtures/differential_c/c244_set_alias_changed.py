"""C244: both names of a set see an insertion."""


def main() -> None:
    xs: set[int] = {1}
    ys: set[int] = xs
    ys.add(2)
    print(len(xs))


if __name__ == "__main__":
    main()
