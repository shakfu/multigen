"""Priority 5 open item: string slices clamp bounds and count negative bounds from the end."""


def main() -> int:
    s: str = "hello"
    print(s[1:3])
    print(s[2:])
    print(s[:-1])
    print(s[-3:])
    print(s[3:1])
    print(s[-99:99])
    return 0


if __name__ == "__main__":
    main()
