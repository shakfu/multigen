"""S8: round half to even on both signs, ord of a multi-byte character, sorted leaves its input alone."""


def main() -> int:
    a: float = 0.5
    b: float = -1.5
    c: float = 3.5
    n: int = 7
    print(round(a))
    print(round(b))
    print(round(c))
    print(round(n))
    print(ord("é"))
    xs: list[float] = [2.5, -1.0, 0.5]
    ys: list[float] = sorted(xs)
    print(ys[0])
    print(xs[0])
    empty: list[int] = []
    zs: list[int] = sorted(empty)
    print(len(zs))
    return 0


if __name__ == "__main__":
    main()
