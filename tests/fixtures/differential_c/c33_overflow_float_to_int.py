"""C33: int() of a float truncates; a float beyond 64 bits stops the program.

A C cast of a double outside long long is undefined.
"""


def main() -> int:
    print(int(-2.7), int(2.7), int(-0.5), int(1e18))
    print(int(1e19))
    return 0


if __name__ == "__main__":
    main()
