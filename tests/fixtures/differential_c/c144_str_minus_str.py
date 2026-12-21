"""C144: str - str is refused; CPython raises TypeError, C printed a pointer difference."""


def main() -> int:
    a: str = "ab"
    print(a - "cd")
    return 0


if __name__ == "__main__":
    main()
