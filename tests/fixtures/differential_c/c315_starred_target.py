"""C315: a starred target of a display."""


def main() -> int:
    a, *b = [1, 2, 3]
    print(a, b)
    return 0


if __name__ == "__main__":
    main()
