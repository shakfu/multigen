"""C274: instances in cycles: replaced in long-lived state, dropped by a function, and passed by a throw."""


class Leaf:
    def __init__(self, text: str) -> None:
        self.text: str = text


class Node:
    def __init__(self, v: int, name: str) -> None:
        self.v: int = v
        self.name: str = name
        self.leaf: Leaf = Leaf(name + "!")
        self.kids: list["Node"] = []
        self.by_id: dict[int, "Node"] = {}
        self.by_name: dict[str, "Node"] = {}
        self.parent: "Node" = self
        self.owner: list["Edge"] = []

    def add(self, other: "Node") -> "Node":
        self.kids.append(other)
        self.by_id[other.v] = other
        self.by_name[other.name] = other
        other.parent = self
        return other


class Edge:
    def __init__(self, a: Node, b: Node, label: str) -> None:
        self.a: Node = a
        self.b: Node = b
        self.label: str = label


class State:
    def __init__(self) -> None:
        self.live: dict[int, Node] = {}
        self.shared: list[Node] = []


def build(n: int) -> Node:
    root: Node = Node(n, "root" + str(n))
    for i in range(3):
        kid = root.add(Node(i, f"kid {n} {i}"))
        e: Edge = Edge(root, kid, "e" + str(i))
        root.owner.append(e)
        kid.owner.append(e)
    return root


def handle(state: State, i: int) -> int:
    root: Node = build(i)
    state.live[i % 5] = root
    root.kids[0].kids = state.shared
    state.shared.append(root.kids[1])
    if len(state.shared) > 4:
        state.shared = [Node(i, "fresh")]
    return root.kids[2].parent.v + len(state.live[i % 5].by_name["kid " + str(i) + " 1"].leaf.text)


def risky(i: int) -> int:
    n: Node = build(i)
    n.kids.append(build(i + 1))
    if i % 3 == 0:
        raise ValueError(n.kids[3].kids[0].name)
    return n.kids[3].owner[0].b.v


def main() -> None:
    state: State = State()
    total: int = 0
    kept: list[Node] = []
    for i in range(200):
        total += handle(state, i)
        try:
            total += risky(i)
        except ValueError as e:
            total += len(str(e))
        kept = [k for k in build(i).kids if k.v > 0]
        kept.sort(key=lambda k: k.parent.kids[0].v - k.v)
        total += sum([build(k.v).parent.v for k in kept])
        total += sum([k.parent.v + len(k.parent.owner[1].label) for k in kept])
    print(total, len(kept), [n.name for n in state.live.values()], kept[0].parent.kids[2].leaf.text)


if __name__ == "__main__":
    main()
