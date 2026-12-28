"""S8: a builtin the C backend does not translate is refused, not emitted as a C call."""


def main() -> int:
    print(ascii("a"))
    return 0


if __name__ == "__main__":
    main()
