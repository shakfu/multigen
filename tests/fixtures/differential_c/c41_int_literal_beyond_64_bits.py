"""C41: an int literal beyond 64 bits is refused before code generation."""


def main() -> int:
    x: int = 18446744073709551616
    print(x)
    return 0


if __name__ == "__main__":
    main()
