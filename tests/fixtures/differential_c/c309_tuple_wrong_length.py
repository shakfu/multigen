"""C309: refused: unpacking a tuple into another number of names."""


def main() -> int:
    t = (1, 2)
    a, b, c = t
    return 0


if __name__ == "__main__":
    main()
