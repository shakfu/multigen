"""C8: indexing a str yields a one-character string, not a char code."""


def main() -> int:
    s: str = "hello"
    print(s[0])
    return 0


if __name__ == "__main__":
    main()
