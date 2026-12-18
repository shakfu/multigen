"""C38: sum() of a list[int] checks each partial sum.

The inline loop wrapped.
"""


def main() -> int:
    xs: list[int] = []
    xs.append(2**62)
    xs.append(2**62 - 1)
    xs.append(-5)
    print(sum(xs))
    xs.append(10)
    print(sum(xs))
    return 0


if __name__ == "__main__":
    main()
