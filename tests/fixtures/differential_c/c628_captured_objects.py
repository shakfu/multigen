"""C628: nonlocal instances, lists of instances, nested lists and an enum."""

from __future__ import annotations

from enum import Enum


class Color(Enum):
    RED = 1
    BLUE = 2


class Node:
    def __init__(self, v: int, next: Node | None = None) -> None:
        self.v = v
        self.next = next


def main() -> None:
    cur = Node(1)
    head: Node | None = None
    color = Color.RED
    f = 1.5
    nodes = [Node(5)]
    grid = [[1, 2], [3]]

    def push(v: int) -> None:
        nonlocal cur, head, color, f, nodes, grid
        head = Node(v, head)
        cur = Node(v * 2, cur)
        color = Color.BLUE if color == Color.RED else Color.RED
        f += 0.5
        nodes = nodes + [cur]
        grid = [[v] * 2] + grid

    push(3)
    print(cur.v, cur.next.v if cur.next is not None else 0, head.v if head is not None else -1)
    push(4)
    print(color, f, len(nodes), nodes[-1].v, grid)
    n = head
    while n is not None:
        print(n.v)
        n = n.next
    cur.v = 77
    print(nodes[-1].v)


main()
