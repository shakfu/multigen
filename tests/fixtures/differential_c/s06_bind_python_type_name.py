"""S6: binding int, a Python type name that is also a C keyword, is refused."""


def main() -> int:
    int = 3
    print(int)
    return 0


if __name__ == "__main__":
    main()
