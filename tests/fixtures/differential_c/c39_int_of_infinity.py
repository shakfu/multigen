"""C39: int(inf) and round(inf) raise OverflowError, as in CPython, with exit status 1.

A C cast of infinity is undefined.
"""


def main() -> int:
    x: float = 1e308 * 10.0
    print(x > 0.0, round(2.5), round(-0.5))
    print(int(x))
    return 0


if __name__ == "__main__":
    main()
