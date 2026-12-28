"""C503: reference cycles through set elements and dict keys are freed."""


class Node:
    def __init__(self, n: int) -> None:
        self.n = n
        self.peers: set[Node] = set()
        self.cost: dict[Node, int] = {}

    def link(self, other: "Node", c: int) -> None:
        self.peers.add(other)
        other.peers.add(self)
        self.cost[other] = c
        other.cost[self] = c


def ring(n: int) -> int:
    ns = [Node(i) for i in range(n)]
    for i in range(n):
        ns[i].link(ns[(i + 1) % n], i)
    total = 0
    for x in ns:
        total += sum(x.cost.values()) + len(x.peers)
        total += sum(p.n for p in x.peers)
    return total


def main() -> None:
    t = 0
    for i in range(2000):
        t += ring(3 + i % 5)
    print(t)


if __name__ == "__main__":
    main()
