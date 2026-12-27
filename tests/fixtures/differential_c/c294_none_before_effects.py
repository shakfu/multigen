"""C294: refused: Python runs loud() before it finds that x is None; the C check would come first."""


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
    print(x + loud(3))


if __name__ == "__main__":
    main()
