"""C616: closures that keep their owner alive, and None or a bound method in one variable."""

from __future__ import annotations

from typing import Callable, Optional


class Timer:
    """Closures that reference their owner: cycles."""

    def __init__(self, name: str) -> None:
        self.name = name
        self.hooks: list[Callable[[], None]] = []
        self.count = 0

    def install(self) -> None:
        def tick() -> None:
            self.count += 1
            print(self.name, self.count)

        self.hooks.append(tick)
        self.hooks.append(lambda: print("hook of", self.name))
        self.hooks.append(self.report)

    def report(self) -> None:
        print("report", self.name, len(self.hooks))

    def run(self) -> None:
        for h in self.hooks:
            h()


def main() -> None:
    for i in range(3):
        t = Timer("t" + str(i))
        t.install()
        t.run()
    last: Optional[Callable[[], None]] = None
    for i in range(3):
        u = Timer("u")
        u.count = i
        last = u.report
    if last:
        last()
    if not last:
        print("never")


main()
