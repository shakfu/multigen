"""C385: module variables that may be None, a memo dict and a grid."""

from __future__ import annotations


class Node:
    def __init__(self, v: int, nxt: "Node | None") -> None:
        self.v = v
        self.nxt = nxt


head: Node | None = None
best: int | None = None
memo: dict[int, int] = {}
grid: list[list[int]] = [[0, 0, 0] for _ in range(2)]


def push(v: int) -> None:
    global head
    head = Node(v, head)


def consider(x: int) -> None:
    global best
    if best is None or x > best:
        best = x


def fib(n: int) -> int:
    if n < 2:
        return n
    if n in memo:
        return memo[n]
    memo[n] = fib(n - 1) + fib(n - 2)
    return memo[n]


def main() -> None:
    for i in range(4):
        push(i)
        consider(i * 2 % 5)
    n = head
    while n is not None:
        print(n.v)
        n = n.nxt
    if head is not None:
        print(head.v)
    print(best, fib(50), len(memo))
    grid[1][2] = 7
    print(grid)
    if best is not None:
        print(best + 1)


if __name__ == "__main__":
    main()
