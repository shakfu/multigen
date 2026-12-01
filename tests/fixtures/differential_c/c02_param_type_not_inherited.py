"""C2: a parameter type in one function does not type a local of the same name in another."""


def f(s: str) -> int:
    return len(s)


def main() -> int:
    s = 7
    print(s + 1)
    return 0


if __name__ == "__main__":
    main()
