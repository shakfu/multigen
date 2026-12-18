"""C47: a float ** too large raises OverflowError, uncaught, as in CPython: exit status 1.

C's pow returned inf.
"""


def main() -> int:
    b: float = 10.0
    print(b**300.0)
    print(b**400.0)
    return 0


if __name__ == "__main__":
    main()
