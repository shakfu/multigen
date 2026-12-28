"""C621: a method returns a closure that disconnects a handler."""

from __future__ import annotations

from typing import Callable, Optional


class Signal:
    def __init__(self) -> None:
        self.slots: dict[int, Callable[[str], None]] = {}
        self.next = 0

    def connect(self, slot: Callable[[str], None]) -> Callable[[], None]:
        key = self.next
        self.next += 1
        self.slots[key] = slot

        def disconnect() -> None:
            del self.slots[key]

        return disconnect

    def send(self, text: str) -> None:
        for key in list(self.slots.keys()):
            self.slots[key](text)


def each(xs: list[int], f: Callable[[int], None], before: Optional[Callable[[], None]] = None) -> None:
    if before is not None:
        before()
    for x in xs:
        f(x)


def main() -> None:
    s = Signal()
    seen: list[str] = []
    off = s.connect(lambda t: seen.append(t))
    s.connect(lambda t: print("got", t))
    s.send("one")
    off()
    s.send("two")
    print(seen, len(s.slots))
    acc: list[int] = []
    each([1, 2], acc.append)
    each([3], acc.append, lambda: print("before"))
    print(acc)
    best = 0

    def consider(n: int) -> None:
        nonlocal best
        if n > best:
            best = n

    each([3, 9, 4], consider)
    print(best)


main()
