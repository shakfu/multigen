"""C148: ~ on a float is refused; CPython raises TypeError, C failed to build."""


def main() -> int:
    x: float = 2.5
    print(~x)
    return 0


if __name__ == "__main__":
    main()
