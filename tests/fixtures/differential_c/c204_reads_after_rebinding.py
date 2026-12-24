"""C204: values read after their owner is rebound, dropped or returned from; each must outlive the read."""


class Node:
    def __init__(self, name: str, vals: list[int]) -> None:
        self.name: str = name
        self.vals: list[int] = vals
        self.kids: list["Node"] = []

    def swap(self, name: str) -> str:
        self.name = "gone" + self.name
        return name + self.name

    def grow(self, xs: list[int]) -> int:
        self.vals = [9]
        return len(xs) + xs[0]

    def first(self) -> "Node":
        return self.kids[0]

    def adopt(self, kid: "Node") -> "Node":
        self.kids.append(kid)
        return kid


class Holder:
    def __init__(self) -> None:
        self.rows: list[list[int]] = []
        self.words: list[str] = []
        self.node: Node = Node("inner", [1])

    def put(self, row: list[int]) -> None:
        self.rows.append(row)

    def replace(self) -> None:
        self.words = ["new"]

    def count(self) -> int:
        n: int = 0
        for w in self.words:
            self.replace()
            n += len(w)
        return n

    def take(self) -> Node:
        return self.node


def pick(flag: bool, a: str, b: str) -> str:
    return a if flag else b


def last_row(m: list[list[int]]) -> list[int]:
    found: list[int] = m[0]
    for row in m:
        found = row
    return found


def build() -> list[list[int]]:
    shared: list[int] = [1, 2]
    out: list[list[int]] = []
    out.append(shared)
    out.append(shared)
    return out


def inner_row() -> list[int]:
    m: list[list[int]] = [[1, 2], [3, 4]]
    return m[1]


def chosen(n: int) -> list[int]:
    a: list[int] = [n]
    b: list[int] = [n, n]
    if n > 1:
        return a
    return b


def early(n: int) -> list[str]:
    ws: list[str] = "p q r".split()
    for w in ws:
        if len(w) > n:
            return ws
    return ["none"]


def member() -> Node:
    ns: list[Node] = [Node("a", [1]), Node("b", [2])]
    return ns[1]


def previous() -> int:
    t: int = 0
    prev: list[int] = [0]
    for i in range(4):
        cur: list[int] = [i, i]
        t += prev[0]
        prev = cur
    return t + prev[1]


def main() -> None:
    vals: list[int] = [1, 2, 3]
    n = Node("n", [1, 2, 3])
    print(n.swap(n.name), n.name, n.grow([7, 7]), len(vals), len(n.vals))
    kid = n.adopt(Node("kid", [5]))
    print(kid.name, n.first().name, n.first().vals)
    h = Holder()
    for i in range(3):
        h.put([i])
    print(h.rows, h.count(), h.words)
    inner = h.take()
    h = Holder()
    print(inner.name, h.node.name)
    s: str = "start"
    s = pick(True, s, "x")
    s = pick(False, "x", s)
    s = s
    print(s, last_row([[1], [2, 3]]), build(), inner_row(), chosen(1), chosen(2), early(0), early(5))
    print(member().name, previous())
    words: list[str] = ["one", "two", "a string much longer than the inline buffer of cstr"]
    saved: str = words[2]
    words[2] = "short"
    longest: str = ""
    for w in words:
        if len(w) >= len(longest):
            longest = w
        words[0] = "changed as well, to something far beyond the inline buffer"
    print(saved, longest, words)
    text: str = "abc"
    for ch in text:
        text = text + ch
    print(text, text[::-1], text.upper().lower().strip())
    d: dict[str, int] = {}
    keys: list[str] = ["k1", "k2", "k1"]
    for key in keys:
        d[key + "!"] = d.get(key + "!", 0) + 1
    e: dict[str, int] = d
    print(d, len(e))
    acc: list[int] = []
    for i in range(3):
        acc = [x + 1 for x in acc] + [i]
        acc = acc[:]
    print(acc)


if __name__ == "__main__":
    main()
