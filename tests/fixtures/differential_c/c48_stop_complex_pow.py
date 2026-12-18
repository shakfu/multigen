"""C48: a negative float to a non-integer power is complex in Python; C stops the program.

C's pow returned nan.
"""


def main() -> int:
    b: float = -8.0
    print(b**2.0)
    print(b ** (1 / 3))
    return 0


if __name__ == "__main__":
    main()
