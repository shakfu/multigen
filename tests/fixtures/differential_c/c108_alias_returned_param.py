"""C108: a function that returns its argument gives the caller a second name for it."""


def ident(xs: list[int]) -> list[int]:
    return xs


def main() -> int:
    xs: list[int] = [1]
    ys: list[int] = ident(xs)
    for i in range(100):
        ys.append(i)
    print(len(xs), len(ys))
    return 0


if __name__ == "__main__":
    main()
