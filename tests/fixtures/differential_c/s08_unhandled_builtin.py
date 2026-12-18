"""S8: a builtin the C backend does not translate is refused, not emitted as a C call."""


def main() -> int:
    print(divmod(7, 2))
    return 0


if __name__ == "__main__":
    main()
