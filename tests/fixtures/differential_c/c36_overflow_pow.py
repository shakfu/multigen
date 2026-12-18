"""C36: ** beyond 64 bits stops the program.

It raised RuntimeError, which try/except could catch.
"""


def main() -> int:
    print(3**39, (-2) ** 63)
    print(3**40)
    return 0


if __name__ == "__main__":
    main()
