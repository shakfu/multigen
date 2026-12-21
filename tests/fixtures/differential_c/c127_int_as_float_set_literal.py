"""C127: an int element in a set[float] literal is refused."""


def main() -> int:
    s: set[float] = {1, 2}
    print(len(s), 1.0 in s)
    return 0


if __name__ == "__main__":
    main()
