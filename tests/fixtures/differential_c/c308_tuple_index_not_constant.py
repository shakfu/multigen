"""C308: refused: an index of a tuple that is not a constant."""


def main() -> int:
    t = (1, 2)
    i = 1
    print(t[i])
    return 0


if __name__ == "__main__":
    main()
