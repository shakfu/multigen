"""C75: `or` over an int and a float may yield either type, so it is refused."""


def main() -> int:
    n: int = 0
    print(n or 2.5)
    return 0


if __name__ == "__main__":
    main()
