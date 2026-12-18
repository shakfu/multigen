"""C34: negating the most negative 64-bit int stops the program.

C's -LLONG_MIN is undefined.
"""


def main() -> int:
    x: int = -(2**62) * 2
    print(x, -(x + 1))
    print(-x)
    return 0


if __name__ == "__main__":
    main()
