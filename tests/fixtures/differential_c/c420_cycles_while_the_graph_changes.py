"""C420: a graph rewired at random: the collector works in slices while fields, lists and dicts change."""


class Node:
    def __init__(self, v: int) -> None:
        self.v: int = v
        self.name: str = "name " + str(v)
        self.next: "Node | None" = None
        self.kids: list["Node"] = []
        self.rows: list[list["Node"]] = []
        self.by_id: dict[int, "Node"] = {}
        self.by_name: dict[str, "Node"] = {}
        self.owner: "Team | None" = None


class Team:
    def __init__(self, lead: Node) -> None:
        self.lead: Node = lead
        self.all: list[Node] = []


class Rng:
    def __init__(self, s: int) -> None:
        self.s = s

    def below(self, n: int) -> int:
        self.s = (self.s * 1103515245 + 12345) % 2147483648
        return (self.s // 65536) % n


def walk(n: Node | None, left: int) -> int:
    if n is None or left == 0:
        return 1
    t = n.v % 1000 + len(n.name)
    t += walk(n.next, left - 1)
    for k in n.kids:
        t += walk(k, left - 1)
    for r in n.rows:
        for k in r:
            t += k.v % 7
    for i in n.by_id:
        t += n.by_id[i].v % 11
    for s in n.by_name:
        t += len(n.by_name[s].name)
    w = n.owner
    if w is not None:
        t += w.lead.v % 13 + len(w.all)
    return t % 1000003


def step(live: list[Node], r: Rng, i: int) -> int:
    a = live[r.below(len(live))]
    b = live[r.below(len(live))]
    op = r.below(16)
    if op == 0:
        a.next = b
    elif op == 1:
        a.kids.append(b)
    elif op == 2:
        a.kids = b.kids
    elif op == 3:
        a.kids = []
    elif op == 4:
        a.by_id[r.below(3)] = b
    elif op == 5:
        a.by_name["k" + str(r.below(3))] = b
    elif op == 6:
        t = Team(a)
        t.all = b.kids
        b.owner = t
    elif op == 7:
        a.rows.append(b.kids)
    elif op == 8:
        a.rows = [[b, a], [b]]
    elif op == 9:
        a.next = b.next
        b.next = None
    elif op == 10:
        a.owner = b.owner
        b.kids = [x for x in a.kids if x.v % 2 == 0]
    elif op == 11:
        a.by_id = b.by_id
        a.by_name = {}
    elif op == 12:
        a.rows = b.rows
    else:
        n = Node(i)
        m = Node(i + 1)
        n.next = m
        m.next = n
        if op == 13:
            m.kids.append(a)
        if op == 14:
            n.kids = a.kids
        live[r.below(len(live))] = n
    if len(a.kids) > 6:
        a.kids = []
    if len(a.rows) > 4:
        a.rows = []
    return walk(live[r.below(len(live))], 3)


def main() -> None:
    r = Rng(7)
    live: list[Node] = [Node(i) for i in range(12)]
    t = 0
    for i in range(4000):
        t = (t + step(live, r, i * 2)) % 1000003
        if i % 997 == 0:
            live[0] = Node(i)
    print(t)
    for i in range(len(live)):
        live[i] = Node(0)
    live.clear()


main()
