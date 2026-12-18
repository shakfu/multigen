"""C42: a range() whose next value would pass 64 bits ends, as Python's does.

The C counter's last increment overflowed, which is undefined; in practice it wrapped and the loop went on.
"""


def main() -> int:
    big: int = 2**62
    largest: int = big - 1 + big
    smallest: int = -big - big
    for i in range(0, largest, big):
        print(i)
    for j in range(-1, smallest, -big):
        print(j)
    xs: list[int] = [k for k in range(1, 10, 4)]
    print(len(xs), xs[2])
    return 0


if __name__ == "__main__":
    main()
