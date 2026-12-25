class Node:
    def __init__(self, v: int, name: str) -> None:
        self.v: int = v
        self.name: str = name
        self.kids: list["Node"] = []

    def drop_kids(self) -> int:
        self.kids.clear()
        return self.v

    def pop_from(self, owner: "Node") -> int:
        owner.kids.pop()
        return self.v + len(self.name)


def clear(ps: list[Node]) -> int:
    ps.clear()
    return 1


def read_after(p: Node, ps: list[Node]) -> int:
    ps.clear()
    return p.v + len(p.name)


def replace(ps: list[Node], i: int) -> int:
    ps[i] = Node(100 + i, "new" + str(i))
    return ps[i].v


def main() -> None:
    root: Node = Node(1, "root")
    root.kids.append(Node(2, "two"))
    print(root.kids[0].pop_from(root), len(root.kids))
    ps: list[Node] = [Node(3, "three" + str(3)), Node(4, "four" + str(4))]
    print(read_after(ps[1], ps), len(ps))
    ps.append(Node(5, "five" + str(5)))
    print(ps[0].v + clear(ps))
    ps.append(Node(6, "six" + str(6)))
    p: Node = ps[0]
    ps.clear()
    print(p.v, p.name)
    ps.append(p)
    q: Node = ps.pop()
    print(q.name, len(ps), q.v)
    ps.append(Node(7, "seven"))
    ps.append(Node(8, "eight"))
    del ps[0]
    print(ps[0].name, replace(ps, 0), ps[0].name)
    ps[0] = ps[0]
    print(ps[0].name)
    for k in ps:
        ps.pop()
        print(k.v, k.name)
    root.kids.append(Node(9, "nine" + str(9)))
    root.kids[0].kids.append(Node(10, "ten" + str(10)))
    for k in root.kids[0].kids:
        root.kids.clear()
        print(k.name)
    root.kids.append(Node(11, "eleven"))
    root = root.kids[0]
    print(root.name, root.drop_kids())
    print(Node(12, "tw" + "elve").name, Node(13, "x").drop_kids())


if __name__ == "__main__":
    main()
