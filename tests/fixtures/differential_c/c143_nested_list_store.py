"""C143: a list[int] stored into a list[list[float]] is refused; it failed to build."""


def main() -> int:
    xs: list[list[float]] = [[0.5]]
    xs[0] = [1, 2]
    print(xs[0][0])
    return 0


if __name__ == "__main__":
    main()
