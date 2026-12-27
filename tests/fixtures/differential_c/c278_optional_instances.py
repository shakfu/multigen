"""C278: `C | None` and `Optional[C]` in fields, locals, parameters, results and containers."""

from typing import Optional


class Node:
    def __init__(self, v: int, next: "Node | None" = None) -> None:
        self.v: int = v
        self.next: Node | None = next
        self.prev: Optional[Node] = None
        self.kids: list[Node] = []

    def last(self) -> "Node":
        n: Node = self
        while n.next is not None:
            n = n.next
        return n

    def after(self, k: int) -> "Node | None":
        n: Node | None = self
        while n and k > 0:
            n = n.next
            k -= 1
        return n


class Ring:
    def __init__(self) -> None:
        self.head: Node | None = None
        self.tail: Node | None = None
        self.size: int = 0

    def push(self, v: int) -> None:
        node: Node = Node(v)
        if self.tail is None:
            self.head = node
        else:
            self.tail.next = node
            node.prev = self.tail
        self.tail = node
        self.size += 1

    def pop_front(self) -> int:
        if not self.head:
            return -1
        node: Node = self.head
        self.head = node.next
        if self.head is None:
            self.tail = None
        else:
            self.head.prev = None
        self.size -= 1
        return node.v

    def back(self) -> list[int]:
        found: list[int] = []
        n: Node | None = self.tail
        while n is not None:
            found.append(n.v)
            n = n.prev
        return found


class Tree:
    def __init__(self, key: int) -> None:
        self.key: int = key
        self.left: Tree | None = None
        self.right: Tree | None = None


def insert(t: Optional[Tree], key: int) -> Tree:
    if t is None:
        return Tree(key)
    if key < t.key:
        t.left = insert(t.left, key)
    else:
        t.right = insert(t.right, key)
    return t


def depth(t: Tree | None) -> int:
    return 0 if t is None else 1 + max(depth(t.left), depth(t.right))


def walk(t: Tree | None, out: list[int]) -> None:
    if t is None:
        return
    walk(t.left, out)
    out.append(t.key)
    walk(t.right, out)


def find(nodes: list[Node], v: int) -> Node | None:
    for n in nodes:
        if n.v == v:
            return n
    return None


def falls_off(n: Node) -> Node | None:
    if n.v > 1:
        return n


def bare(n: Node) -> Node | None:
    if n.v > 1:
        return n
    return


def reverse(head: Node | None) -> Node | None:
    before: Node | None = None
    while head is not None:
        rest: Node | None = head.next
        head.next = before
        before = head
        head = rest
    return before


def main() -> int:
    r: Ring = Ring()
    print(r.pop_front(), r.head is None, r.back())
    for i in range(5):
        r.push(i * i)
    print(r.pop_front(), r.pop_front(), r.size, r.back(), r.head == r.tail, r.head is not r.tail)
    root: Tree | None = None
    order: list[int] = [5, 2, 8, 1, 9, 3, 7]
    for k in order:
        root = insert(root, k)
    keys: list[int] = []
    walk(root, keys)
    print(keys, depth(root), depth(None))
    chain: Node | None = Node(1, Node(2, Node(3)))
    chain = reverse(chain)
    if chain is not None and chain.next is not None:
        print(chain.v, chain.next.v, chain.last().v)
        far: Node | None = chain.after(7)
        near: Node | None = chain.after(2)
        print(far is None, near is None, bool(near is not None and near.v == 1), not far, not near)
        pick: Node = far or chain
        both: Node | None = near and near.next
        other: Node | None = near if far else None
        print(pick.v, both is None, other is None, None is other, both == None)  # noqa: E711
    nodes: list[Node] = [Node(i) for i in range(4)]
    hit: Node | None = find(nodes, 2)
    miss: Node | None = find(nodes, 9)
    print(
        hit is nodes[2], miss is None, falls_off(nodes[0]) is None, falls_off(nodes[2]) is None, bare(nodes[1]) is None
    )
    slots: list[Node | None] = [None, nodes[1], None]
    slots.append(None)
    slots[0] = nodes[3]
    print([s is None for s in slots], sum([s.v for s in slots if s is not None]), len(slots))
    table: dict[str, Node | None] = {"a": nodes[1], "b": None}
    table["c"] = nodes[2]
    found: Node | None = table.get("a")
    print(found is None, table.get("z") is None, table["b"] is None, table.get("q", None) is None)
    by_id: dict[int, Node] = {}
    for n in nodes:
        by_id[n.v] = n
    print([after is None for after in [n.next for n in nodes]])
    entry = by_id.get(3)
    if entry:
        print(entry.v)
    gone: Node | None = by_id.pop(3, None)
    print(gone is None, by_id.pop(3, None) is None, len(by_id))
    return 0


if __name__ == "__main__":
    main()
