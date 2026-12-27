"""C296: refused: a union of two types other than None."""


def mk(n: int) -> int | None:
    return n if n >= 0 else None


def ms(n: int) -> str | None:
    if n < 0:
        return None
    return "s" + str(n)


def loud(n: int) -> int:
    print("loud", n)
    return n


def f(x: int | str) -> int:
    return 1


def main() -> None:
    print(f(1))


if __name__ == "__main__":
    main()
