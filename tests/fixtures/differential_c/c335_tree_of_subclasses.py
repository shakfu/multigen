"""C335: a tree whose nodes have several classes and refer to their parents."""


class Node:
    def __init__(self) -> None:
        self.parent: Node | None = None
        self.kids: list[Node] = []

    def add(self, k: "Node") -> None:
        k.parent = self
        self.kids.append(k)

    def value(self) -> int:
        return 0


class Num(Node):
    def __init__(self, v: int) -> None:
        super().__init__()
        self.v = v

    def value(self) -> int:
        return self.v


class Add(Node):
    def value(self) -> int:
        t = 0
        for k in self.kids:
            t += k.value()
        return t


def build(n: int) -> Node:
    root = Add()
    for i in range(n):
        root.add(Num(i))
    sub = Add()
    sub.add(Num(100))
    root.add(sub)
    return root


def main() -> None:
    r = build(4)
    print(r.value())
    k = r.kids[0]
    if k.parent is not None:
        print(k.parent.value(), k.parent is r)
    first: Node = Num(3) if len(r.kids) > 2 else Add()
    print(first.value())


if __name__ == "__main__":
    main()
