"""C607: a method stores closures that read self in a field."""

from __future__ import annotations

from typing import Callable, Optional


class Node:
    def __init__(self, name: str) -> None:
        self.name = name
        self.action: Optional[Callable[[], str]] = None

    def label(self) -> str:
        return "node " + self.name

    def arm(self) -> None:
        self.action = lambda: self.label() + "!"

    def arm2(self) -> None:
        def go() -> str:
            return self.name * 2

        self.action = go

    def fire(self) -> str:
        if self.action is None:
            return "none"
        return self.action()


def main() -> None:
    n = Node("a")
    print(n.fire())
    n.arm()
    print(n.fire())
    n.name = "b"
    print(n.fire())
    n.arm2()
    print(n.fire())
    n.action = n.label
    print(n.fire())
    n.action = None
    print(n.fire())
    m = Node("m")
    m.arm()


main()
