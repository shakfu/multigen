"""C397: int() skips the same whitespace as CPython, and stops at digits other than 0-9."""


def main() -> None:
    print(int("\u00a042\u2003"), int("\n-7\u00a0"), float("\u00a02.5"))
    try:
        print(int("\x1c7"))
    except ValueError as e:
        print(e)
    try:
        print(int("4\u00e9"))
    except ValueError as e:
        print(e)
    print(int("\u0664\u0662"))


if __name__ == "__main__":
    main()
