"""C74: set operators are refused, not emitted as C arithmetic on structs."""


def main() -> int:
    a: set[int] = {1, 2}
    b: set[int] = {2, 3}
    c: set[int] = a | b
    print(len(c))
    return 0


if __name__ == "__main__":
    main()
