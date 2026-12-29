"""C734: a recursion that is too deep raises RecursionError at CPython's depth, and may hold a `try` in each call."""

from __future__ import annotations

from dataclasses import dataclass
from typing import Callable


class Deep:
    def __init__(self) -> None:
        self.last = 0

    def down(self, n: int) -> int:
        self.last = n
        return self.down(n + 1) + 1

    def even(self, n: int) -> bool:
        self.last = n
        return n < 0 or self.odd(n + 1)

    def odd(self, n: int) -> bool:
        self.last = n
        return self.even(n + 1)


@dataclass
class Node:
    v: int
    nxt: Node | None = None


@dataclass
class Tree:
    v: int
    kids: list[Tree]


class Level:
    def level(self, d: Deep, n: int) -> int:
        return n


class Lower(Level):
    def __init__(self, n: int) -> None:
        self.inner: Level = Level()

    def level(self, d: Deep, n: int) -> int:
        d.last = n
        return self.level(d, n + 1)


def endless(n: int) -> int:
    return endless(n + 1)


def fact(n: int) -> int:
    return 1 if n < 2 else n % 7 + fact(n - 1)


def with_try(d: Deep, n: int) -> int:
    try:
        d.last = n
        return with_try(d, n + 1)
    except ValueError:
        return 0


def unwinding(n: int) -> int:
    try:
        return unwinding(n + 1)
    except RecursionError:
        return n
    finally:
        if n < 4:
            print("leaving", n)


def text(s: str, n: int) -> str:
    return text(s + "a", n - 1) if n else s


def apply(f: Callable[[int], int], n: int) -> int:
    return f(n)


def by_value(n: int) -> int:
    return apply(by_value, n + 1)


def chain(n: int) -> Node | None:
    head: Node | None = None
    for i in range(n):
        head = Node(i, head)
    return head


def tower(n: int) -> Tree:
    t = Tree(0, [])
    for i in range(n):
        t = Tree(i, [t])
    return t


def limit_of(f: Callable[[int], int]) -> int:
    lo, hi = 1, 5000
    while lo < hi:
        mid = (lo + hi + 1) // 2
        try:
            f(mid)
            lo = mid
        except RecursionError:
            hi = mid - 1
    return lo


def main() -> None:
    d = Deep()
    for i in range(3):
        try:
            print(d.down(i))
        except RecursionError as e:
            print(e, d.last)
    try:
        print(d.even(1))
    except RuntimeError as e:
        print("runtime", e, d.last)
    try:
        endless(0)
    except (ValueError, RecursionError):
        print("tuple")
    try:
        with_try(d, 1)
    except Exception as e:
        print(e, d.last)
    try:
        Lower(1).level(d, 1)
    except RecursionError:
        print(d.last)
    print(unwinding(1))
    print(limit_of(fact))
    try:
        by_value(1)
    except RecursionError:
        print("by value")
    print(len(text("", 900)))
    a, b = chain(900), chain(900)
    print(a == b)
    c, e2 = chain(1200), chain(1200)
    try:
        print(c == e2)
    except RecursionError as e:
        print("eq", e)
    s = str(chain(400))
    print(len(s))
    try:
        print(str(c))
    except RecursionError as e:
        print("repr", e)
    try:
        print(tower(1500) == tower(1500))
    except RecursionError as e:
        print("tree", e)
    print(fact(990))


main()
