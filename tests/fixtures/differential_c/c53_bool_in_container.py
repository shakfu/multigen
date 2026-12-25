"""C53: a bool stored in a list[int] is refused.

C held it as an int and printed 1 where CPython prints True. A list[bool] holds it: see C216.
"""


def main() -> int:
    xs: list[int] = [5, 6]
    xs.append(3 > 2)
    flags: list[bool] = [True, False]
    print(xs[2], flags[0], flags[1])
    return 0


if __name__ == "__main__":
    main()
