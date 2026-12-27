"""C295: refused: which equal ints are one object depends on CPython's cache."""


def mk(n: int) -> int | None:
    return n if n >= 0 else None


def ms(n: int) -> str | None:
    if n < 0:
        return None
    return "s" + str(n)


def loud(n: int) -> int:
    print("loud", n)
    return n


def main() -> None:
    x = mk(4)
    y = mk(4)
    print(x is y)


if __name__ == "__main__":
    main()
