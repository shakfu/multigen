"""S8: a builtin the C backend does not translate is refused, not emitted as a C call."""


def main() -> int:
    print(chr(97))
    return 0


if __name__ == "__main__":
    main()
