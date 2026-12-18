"""C85: list, dict and set comprehensions with filters, over ranges, lists and items()."""


def main() -> int:
    xs: list[int] = [1, 2, 3, 4, 5, 6]
    sq: list[int] = [x * x for x in xs]
    ev: list[int] = [x for x in xs if x % 2 == 0]
    r: list[int] = [i * 2 for i in range(5)]
    print(len(sq), sq[5], len(ev), ev[2], r[4])
    d: dict[int, int] = {x: x * 10 for x in range(1, 7) if x > 3}
    print(len(d), d[4], d[6])
    st: set[int] = {x % 3 for x in range(1, 7)}
    print(len(st), 0 in st)
    words: list[str] = ["apple", "bob", "kiwi"]
    lens: dict[str, int] = {}
    for w in words:
        lens[w] = len(w)
    up: list[str] = [w.upper() for w in words if len(w) > 3]
    print(lens["bob"], up[0], up[1], len(up))
    fs: list[float] = [x / 2 for x in xs]
    print(fs[0], sum(fs))
    big: list[int] = [x for x in xs if x > 2]
    total: int = sum(big)
    print(total)
    return 0


if __name__ == "__main__":
    main()
