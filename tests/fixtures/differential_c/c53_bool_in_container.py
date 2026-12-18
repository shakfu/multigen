"""C53: a bool stored in a container is refused.

Containers held it as an int: C printed 1 0 1 where CPython prints True False True.
"""


def main() -> int:
    xs: list[int] = [5, 6]
    xs.append(3 > 2)
    flags: list[bool] = [True, False]
    print(xs[2], flags[0], flags[1])
    return 0


if __name__ == "__main__":
    main()
