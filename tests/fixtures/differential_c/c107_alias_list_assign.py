"""C107: both names of a list see it grow."""


def main() -> int:
    xs: list[int] = [1]
    ys: list[int] = xs
    for i in range(100):
        ys.append(i)
    print(len(xs), len(ys), xs[0])
    return 0


if __name__ == "__main__":
    main()
