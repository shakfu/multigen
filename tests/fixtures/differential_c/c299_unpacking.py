"""C299: values are read before any is stored, left to right, as Python does."""


class C:
    def __init__(self) -> None:
        self.n: int = 0

    def tick(self, s: str) -> int:
        self.n += 1
        print(s, self.n)
        return self.n


def case_effects() -> None:
    c = C()
    a, b = (c.tick("a"), c.tick("b"))
    print(a, b)
    t = (c.tick("x"), c.tick("y"))
    print(t)
    xs = [0, 0, 0, 0, 0, 0, 0, 0, 0]
    xs[c.tick("i")], xs[c.tick("j")] = (c.tick("v"), c.tick("w"))
    print(xs)
    if (c.tick("l"), 1) < (c.tick("r"), 0):
        print("less")


def case_shadow() -> None:
    t = (1, 2)
    u = t
    t = (3, 4)
    print(t, u)
    for i in range(3):
        t = (t[1], t[0] + i)
        print(t)
    a, b = t
    b, a = (a, b)
    a, b = (b, a + b)
    print(a, b)
    xs = [1, 2, 3]
    i = 0
    i, xs[i] = (2, 9)
    print(i, xs)


def case_rotate() -> None:
    a, b, c = (1, 2, 3)
    a, b, c = (c, a, b)
    print(a, b, c)
    s, t = ("x", "y")
    s, t = (t, s + t)
    print(s, t)
    (p, q), r = ((1, 2), "z")
    print(p, q, r)
    [m, n] = [5, 6]
    print(m, n)


def cut(s: str) -> tuple[str, str]:
    i = s.find("=")
    return (s[:i], s[i + 1 :])


def case_strs() -> None:
    k, v = cut("a=bc")
    print(k, v)
    out: list[tuple[str, str]] = []
    for part in "x=1;y=22".split(";"):
        out.append(cut(part))
    print(out)
    k, v = "p q".split()
    print(k + v)
    d = {k: v for k, v in out}
    print(d)
    print([a + b for a, b in out])


def g() -> tuple[int, int]:
    return (3, 4)


def case_chain() -> None:
    x = y = g()
    print(x, y, x == y)
    a = b, c = g()
    print(a, b, c)
    a1, b1 = c1, d1 = (1, 2)
    print(a1, b1, c1, d1)
    p = q = [1]
    p.append(2)
    print(q)


def case_nested_unpack() -> None:
    data = [((1, 2), "a"), ((3, 4), "b")]
    for (x, y), s in data:
        print(x, y, s)
    for i, ((x, y), s) in enumerate(data):
        print(i, x + y, s)
    print([x * y for (x, y), s in data], {s: x for (x, y), s in data})
    (a, b), c = data[0]
    print(a, b, c)
    print([p for p, s in data if s == "b"])


def pair() -> tuple[str, list[int]]:
    return ("a", [1])


def case_swaptypes() -> None:
    s, xs = pair()
    s, xs = ("b", [2])
    xs.append(1)
    print(s, xs)
    t: tuple[str, list[int]] = pair()
    t[1].append(5)
    print(t)


def main() -> None:
    case_effects()
    case_shadow()
    case_rotate()
    case_strs()
    case_chain()
    case_nested_unpack()
    case_swaptypes()


if __name__ == "__main__":
    main()
