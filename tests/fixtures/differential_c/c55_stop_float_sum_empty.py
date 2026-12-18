"""C55: sum() of an empty list[float] stops the program: CPython returns the int 0, which a C double cannot hold.

C printed 0.0; CPython prints 0.
"""


def main() -> int:
    xs: list[float] = [1.5]
    print(sum(xs))
    xs.pop()
    print(sum(xs))
    return 0


if __name__ == "__main__":
    main()
