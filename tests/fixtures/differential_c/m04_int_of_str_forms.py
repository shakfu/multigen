"""M4: int() of a str accepts whitespace, a sign and underscores, and raises ValueError otherwise."""


def main() -> int:
    print(int(" -42 "))
    print(int("+1_000"))
    print(int("-9223372036854775808"))
    s: str = "12a"
    try:
        print(int(s))
    except ValueError:
        print("ValueError")
    print(int("1__0"))
    return 0


if __name__ == "__main__":
    main()
