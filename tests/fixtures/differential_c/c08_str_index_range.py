"""C8: str indexing returns one-character strings; out of range raises IndexError."""


def main() -> int:
    s: str = "hello"
    print(s[4])
    print(s[1] + s[0])
    print(s[9])
    return 0


if __name__ == "__main__":
    main()
