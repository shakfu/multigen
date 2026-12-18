"""C27: a loop over a set whose output depends on iteration order is refused.

C printed 40 1000 2 17 9 3; CPython prints 17 2 3 40 1000 9.
"""


def main() -> int:
    s: set[int] = {40, 3, 17, 1000, 2, 9}
    for x in s:
        print(x)
    return 0


if __name__ == "__main__":
    main()
