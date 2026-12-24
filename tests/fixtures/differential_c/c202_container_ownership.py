"""C202: lists, dicts and sets are freed with their owner, and kept when a call returns or stores them."""


class Bag:
    def __init__(self, items: list[int]) -> None:
        self.items: list[int] = items

    def snapshot(self) -> list[int]:
        return self.items

    def copy(self) -> list[int]:
        return self.items[:]


def evens(n: int) -> list[int]:
    out: list[int] = []
    for i in range(n):
        if i % 2 == 0:
            out.append(i)
    return out


def ident(xs: list[int]) -> list[int]:
    return xs


def through(xs: list[int]) -> list[int]:
    return ident(xs)


def keep() -> list[int]:
    ys: list[int] = [1, 2, 3]
    return through(ys)


def grid(n: int) -> list[list[int]]:
    m: list[list[int]] = []
    for i in range(n):
        row: list[int] = []
        for j in range(n):
            row.append(i * j)
        m.append(row)
    return m


def total(m: list[list[int]]) -> int:
    t: int = 0
    for row in m:
        t += sum(row)
    return t


def first(m: list[list[int]]) -> list[int]:
    return m[0]


def words(s: str) -> list[str]:
    parts: list[str] = s.split()
    return parts


def count(s: str) -> dict[str, int]:
    d: dict[str, int] = {}
    for w in s.split():
        d[w] = d.get(w, 0) + 1
    return d


def bad(n: int) -> int:
    xs: list[int] = evens(n)
    ws: list[str] = [str(x) + "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" for x in xs]
    return xs[len(ws) + n]


def main() -> None:
    k = keep()
    print(k, len(k))
    r = first(grid(3))
    print(r)
    b = Bag([4, 5])
    s = b.snapshot()
    c = b.copy()
    print(s, c, b.items)
    acc: list[int] = []
    for i in range(4):
        g = grid(i + 1)
        acc = evens(i) + acc[:2]
        acc += [i, i]
        u: set[int] = {i, i + 1}
        print(total(g), len(g[0]), sum(evens(i + 3)), acc, len(u), len(acc[1:]), i in u)
        d = count(f"a b a c{i} averyveryveryveryveryverylongwordindeed")
        for key, v in d.items():
            print(key, v, end=";")
        print(
            len(words("x y z")),
            "-".join(words("p qqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqq")),
            sorted(evens(5)),
        )
        try:
            print(bad(i))
        except IndexError:
            print("bad")
    if evens(1):
        print("yes")
    evens(3)
    sq: dict[int, int] = {x: x * x for x in range(3)}
    sq = {x: x for x in range(2)}
    print(sq)


if __name__ == "__main__":
    main()
