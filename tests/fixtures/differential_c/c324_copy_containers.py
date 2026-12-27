"""C324: copy() of a list, set or dict is shallow and independent."""


class Bag:
    def __init__(self) -> None:
        self.xs: list[int] = [1, 2]
        self.seen: set[str] = {"a"}


def make(n: int) -> list[str]:
    print("make", n)
    return ["x" + str(n), "y"]


def main() -> None:
    xs = [3, 1, 2]
    ys = xs.copy()
    ys.append(9)
    print(xs, ys, len(xs.copy()), xs.copy()[1])
    d = {"b": 1, "a": 2}
    e = d.copy()
    e["c"] = 3
    print(d, e)
    s = {1, 2}
    t = s.copy()
    t.add(5)
    print(sorted(s), sorted(t))
    w = make(1).copy()
    w[0] = "q"
    print(w)
    make(2).copy().append("z")
    b = Bag()
    zs = b.xs.copy()
    zs.append(3)
    print(b.xs, zs, sorted(b.seen.copy()))
    rows = [[1], [2]]
    r2 = rows.copy()
    r2.append([3])
    r2[0].append(7)
    print(rows, r2)
    g: dict[str, list[int]] = {"k": [1]}
    h = g.copy()
    h["k"].append(2)
    print(g, h)
    for x in xs.copy():
        xs.append(x)
    print(xs)


if __name__ == "__main__":
    main()
