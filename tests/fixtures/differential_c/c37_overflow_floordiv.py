"""C37: the most negative 64-bit int // -1 stops the program.

It raised RuntimeError, which try/except could catch.
"""


def main() -> int:
    x: int = -(2**62) * 2
    print(x // 1, x % -1, x // 2)
    print(x // -1)
    return 0


if __name__ == "__main__":
    main()
