"""C163: print() of a set is refused; CPython's set order is not reproduced."""


def main() -> int:
    s: set[int] = {3, 1}
    print(s)
    return 0


if __name__ == "__main__":
    main()
