"""C32: int() of a str beyond 64 bits stops the program.

It raised ValueError, which a handler for bad input would catch.
"""


def main() -> int:
    print(int("9223372036854775807"))
    try:
        print(int("12x"))
    except ValueError:
        print("invalid")
    print(int("9223372036854775808"))
    return 0


if __name__ == "__main__":
    main()
