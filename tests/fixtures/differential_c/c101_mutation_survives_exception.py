"""C101: a mutated container parameter is the caller's object, also when an exception leaves the callee."""


def grow(xs: list[int], n: int) -> None:
    xs.append(n)
    if n > 1:
        raise ValueError("big")
    xs.append(n + 100)


def main() -> int:
    ys: list[int] = []
    grow(ys, 1)
    try:
        grow(ys, 5)
    except ValueError:
        print("caught")
    print(len(ys), ys[0], ys[1], ys[2])
    return 0


if __name__ == "__main__":
    main()
