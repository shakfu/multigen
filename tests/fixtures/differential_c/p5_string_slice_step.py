"""Priority 5 open item: a string slice with a step is refused."""


def main() -> int:
    s: str = "hello"
    print(s[::2])
    return 0


if __name__ == "__main__":
    main()
