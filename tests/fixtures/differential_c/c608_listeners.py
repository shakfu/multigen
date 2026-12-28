"""C608: handlers in a dict: remove, in and == of functions and bound methods."""

from typing import Callable


class Bus:
    def __init__(self) -> None:
        self.handlers: dict[str, list[Callable[[int], None]]] = {}

    def on(self, name: str, f: Callable[[int], None]) -> None:
        self.handlers.setdefault(name, []).append(f)

    def off(self, name: str, f: Callable[[int], None]) -> None:
        self.handlers[name].remove(f)

    def emit(self, name: str, value: int) -> None:
        for f in self.handlers.get(name, []):
            f(value)


class Sum:
    def __init__(self) -> None:
        self.total = 0

    def add(self, n: int) -> None:
        self.total += n


def show(n: int) -> None:
    print("show", n)


def main() -> None:
    bus = Bus()
    s = Sum()
    t = Sum()
    bus.on("x", show)
    bus.on("x", s.add)
    bus.on("x", t.add)
    bus.emit("x", 3)
    bus.off("x", s.add)
    bus.emit("x", 4)
    print(s.total, t.total)
    print(show == show, s.add == t.add, s.add == s.add)
    fs = bus.handlers["x"]
    print(len(fs), show in fs, s.add in fs, t.add in fs)
    try:
        bus.off("x", s.add)
    except ValueError:
        print("gone")


main()
