class Link:
    def __init__(self, v: int) -> None:
        self.v: int = v
        self.after: list["Link"] = []


class Holder:
    def __init__(self, first: Link) -> None:
        self.cur: Link = first
        self.seen: dict[str, Link] = {}
        self.byid: dict[int, Link] = {}

    def advance(self) -> Link:
        self.cur = self.cur.after[0]
        return self.cur

    def swap(self, other: "Holder") -> None:
        t: Link = self.cur
        self.cur = other.cur
        other.cur = t


def chain(n: int) -> Link:
    head: Link = Link(0)
    for i in range(1, n):
        new: Link = Link(i)
        new.after.append(head)
        head = new
    return head


def last(p: Link) -> Link:
    while len(p.after) > 0:
        p = p.after[0]
    return p


def pick(a: Link, b: Link, first: bool) -> Link:
    return a if first else b


def swapped() -> None:
    a: Holder = Holder(Link(76))
    b: Holder = Holder(Link(77))
    a.swap(b)
    print(a.cur.v, b.cur.v)


def main() -> None:
    c: Link = chain(200000)
    print(c.v, last(c).v)
    h: Holder = Holder(c)
    c = Link(-1)
    print(h.cur.v, h.advance().v, h.advance().v)
    swapped()
    h.seen["a"] = h.cur
    h.seen["a"] = Link(5)
    h.seen["b"] = Link(6)
    print(h.seen["a"].v, h.seen.get("z", Link(9)).v, h.seen.pop("a").v, len(h.seen))
    h.byid[1] = h.seen["b"]
    h.byid[2] = Link(8)
    x: Link = h.byid.pop(2, c)
    y: Link = h.byid.pop(3, c)
    h.byid.clear()
    print(x.v, y.v, pick(x, y, True).v, pick(x, Link(3), False).v)
    for k, w in h.seen.items():
        print(k, w.v)
    for w in h.seen.values():
        x = w
    print(x.v, h.seen.setdefault("n", Link(4)).v, h.seen.setdefault("n", Link(44)).v)
    del h.seen["n"]
    h.cur = h.cur
    print(h.cur.v)
    total: int = 0
    while h.cur.v > 0:
        total += h.cur.v
        h.cur = Link(h.cur.v - 7)
    print(total)


if __name__ == "__main__":
    main()
