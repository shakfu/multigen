"""C282: a list as a default is refused: every call would share it."""


def f(a: int, xs: list[int] = []) -> int:
    xs.append(a)
    return len(xs)


def main() -> None:
    print(f(1), f(2))


if __name__ == "__main__":
    main()
