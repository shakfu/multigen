"""C433: starred targets: lists, strings, tuples, displays, loops, comprehensions, fields and too few values."""


class Holder:
    def __init__(self) -> None:
        self.head = 0
        self.tail: list[int] = []


def total(xs: list[int]) -> int:
    if not xs:
        return 0
    first, *rest = xs
    return first + total(rest)


def pair() -> tuple[str, int, int]:
    print("pair")
    return "p", 2, 3


def parse(line: str) -> str:
    try:
        command, *arguments = line.split()
        return f"{command} {arguments} {len(arguments)}"
    except ValueError as error:
        return str(error)


def main() -> None:
    xs = [1, 2, 3, 4]
    first, *rest = xs
    print(first, rest)
    *init, last = xs
    print(init, last)
    a, *mid, z = xs
    print(a, mid, z)
    a, b, *none, y, z = xs
    print(a, b, none, y, z)
    rest.append(9)
    print(xs, rest, total(xs))
    name, *numbers = pair()
    print(name, numbers)
    x, *xs = xs
    print(x, xs)
    c, *chars = "h\u00e9llo"
    print(c, chars)
    p, *q, r = 1, "a", "b", 2.5
    print(p, q, r)
    (i, *j), k = [5, 6, 7], "k"
    print(i, j, k)
    print(parse("copy a b"), parse("list"), parse("  "))
    rows: list[list[str]] = [["ann", "x", "y"], ["bob"]]
    for who, *what in rows:
        print(who, what)
    header, *body = rows
    print(header, body)
    body[0].append("shared")
    print(rows)
    ts = [(1, 2, 3), (4, 5, 6)]
    print([sum(others) * one for one, *others in ts], [(h, t) for *h, t in ts])
    for n, (s, *t) in enumerate(ts):
        print(n, s, t)
    holder = Holder()
    holder.head, *holder.tail = xs
    print(holder.head, holder.tail)
    ys = [1, 2, 3]
    ys[2], *others, ys[0] = ys
    print(ys, others)
    ys[1], ys[0], ys[2] = ys
    print(ys)
    [m, *_] = ys
    print(m)
    try:
        d, e, *f = rows
        print(d, e, f)
        d, e, *f = rows[1:]
        print(d, e, f)
    except ValueError as error:
        print(error)
    u, v, w = "abc"
    print(u, v, w)


if __name__ == "__main__":
    main()
