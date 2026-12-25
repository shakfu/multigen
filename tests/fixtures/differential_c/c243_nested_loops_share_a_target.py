"""C243: an inner loop rebinds the target of the loop around it."""


def main() -> None:
    xs: list[int] = [1, 2]
    ys: list[int] = [7, 8]
    for x in xs:
        for x in ys:
            print("in", x)
        print("after", x)


if __name__ == "__main__":
    main()
