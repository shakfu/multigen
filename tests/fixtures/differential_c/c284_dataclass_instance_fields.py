"""C284: dataclass fields that hold instances or None, and default_factory."""

from dataclasses import dataclass, field


@dataclass
class Point:
    x: int = 0
    y: int = 0


@dataclass
class Node:
    v: int
    next: "Node | None" = None
    kids: list["Node"] = field(default_factory=list)
    at: Point = field(default_factory=Point)
    names: dict[str, int] = field(default_factory=dict)
    seen: set[int] = field(default_factory=set)
    label: str = field(default="none")

    def add(self, child: "Node") -> "Node":
        self.kids.append(child)
        return child

    def total(self) -> int:
        return self.v + sum([k.total() for k in self.kids])


@dataclass
class Pair:
    a: Point
    b: Point


def length(n: Node | None) -> int:
    count: int = 0
    while n is not None:
        count += 1
        n = n.next
    return count


def main() -> int:
    chain: Node = Node(1, Node(2, Node(3)))
    print(length(chain), length(None), chain.next is not None, chain.label)
    root: Node = Node(10, label="root")
    root.add(Node(5)).add(Node(6, at=Point(y=4)))
    root.add(chain)
    root.names["k"] = 1
    root.seen.add(3)
    root.at.x = 9
    other: Node = Node(0)
    print(root.total(), len(other.kids), len(other.names), len(other.seen), other.at.x, root.label)
    print(root.kids[0].kids[0].at.y, root.at == Point(9), root.at == other.at)
    p: Point = Point(1, 2)
    pair: Pair = Pair(p, p)
    pair.a.x = 7
    print(pair.b.x, pair.a is pair.b)
    total: int = 0
    for i in range(3000):
        a: Node = Node(i)
        b: Node = Node(i + 1, a)
        a.next = b
        total += b.next.v if b.next is not None else 0
    print(total)
    try:
        print(other.next.v)
    except Exception as e:
        print(e)
    return 0


if __name__ == "__main__":
    main()
