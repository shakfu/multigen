"""C190: a tree whose nodes hold list[Node]; recursion, fields and functions over it."""


class Node:
    def __init__(self, name: str) -> None:
        self.name: str = name
        self.children: list[Node] = []

    def add(self, child: "Node") -> "Node":
        self.children.append(child)
        return child

    def size(self) -> int:
        n: int = 1
        for c in self.children:
            n += c.size()
        return n


def depth(node: Node) -> int:
    best: int = 0
    for c in node.children:
        d: int = depth(c)
        if d > best:
            best = d
    return best + 1


def names(node: Node, out: list[str]) -> None:
    out.append(node.name)
    for c in node.children:
        names(c, out)


class Team:
    def __init__(self) -> None:
        self.members: list[Node] = []
        self.index: dict[str, Node] = {}

    def join(self, n: Node) -> None:
        self.members.append(n)
        self.index[n.name] = n


def grow(ps: list[Node], name: str) -> None:
    ps.append(Node(name))


def main() -> None:
    root: Node = Node("root")
    a: Node = root.add(Node("a"))
    a.add(Node("a1"))
    a.add(Node("a2"))
    root.add(Node("b"))
    print(root.size(), depth(root), len(root.children))
    out: list[str] = []
    names(root, out)
    print(out)
    team: Team = Team()
    team.join(a)
    team.join(root)
    team.index["a"].name = "A"
    print(a.name, team.members[0].name, len(team.members))
    first: Node = team.members[0]
    team.members.append(Node("late"))
    print(first.name, team.members[2].name)
    grow(team.members, "grown")
    print(len(team.members), team.members[-1].name)
    for m in team.members:
        m.name = m.name + "!"
    print(a.name, root.name)
    i: int = 0
    while i < len(team.members):
        if team.members[i].name == "late!":
            print("found", i)
        i += 1


if __name__ == "__main__":
    main()
