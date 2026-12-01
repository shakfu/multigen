"""C11: str() and f-strings of a bool and an int."""


def main() -> int:
    flag: bool = False
    n: int = -42
    print(str(flag))
    print(str(n))
    print(f"{n} {flag}")
    return 0


if __name__ == "__main__":
    main()
