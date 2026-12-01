"""C8: comparing an indexed character with a string literal."""


def main() -> int:
    s: str = "hello"
    if s[0] == "h":
        print("yes")
    return 0


if __name__ == "__main__":
    main()
