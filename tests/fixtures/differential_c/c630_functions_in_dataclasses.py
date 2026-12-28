"""C630: Callable fields of dataclasses, also Optional."""

from dataclasses import dataclass, field
from typing import Callable, Optional


@dataclass
class Cmd:
    name: str
    run: Callable[[int], int]


@dataclass
class Conf:
    on_done: Optional[Callable[[str], None]] = None
    hooks: list[Callable[[], None]] = field(default_factory=list)


def main() -> None:
    cs = [Cmd("a", lambda x: x + 1), Cmd("b", abs)]
    for c in cs:
        print(c.name, c.run(-5))
    conf = Conf()
    print(conf.on_done is None)
    conf.on_done = lambda s: print("done", s)
    conf.hooks.append(lambda: print("hook"))
    if conf.on_done is not None:
        conf.on_done("x")
    if conf.on_done:
        conf.on_done("y")
    for h in conf.hooks:
        h()


main()
