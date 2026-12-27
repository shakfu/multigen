"""C315: refused: a starred target."""


def main() -> int:
    a, *b = [1, 2, 3]
    print(a, b)
    return 0


if __name__ == "__main__":
    main()
