"""C314: refused: tuple concatenation."""


def main() -> int:
    t = (1, 2) + (3,)
    print(t)
    return 0


if __name__ == "__main__":
    main()
