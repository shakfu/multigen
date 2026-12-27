"""C311: refused: a name that holds tuples of two types."""


def main() -> int:
    t = (1, 2)
    t = (1, "a")
    print(t)
    return 0


if __name__ == "__main__":
    main()
