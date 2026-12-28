"""C99: f-string a conversion flag."""


def main() -> int:
    s: str = "a"
    print(f"{s!r}")
    return 0


if __name__ == "__main__":
    main()
