"""C35: abs() of the most negative 64-bit int stops the program.

It returned the input, a negative number.
"""


def main() -> int:
    x: int = -(2**62) * 2
    print(abs(x + 1))
    print(abs(x))
    return 0


if __name__ == "__main__":
    main()
