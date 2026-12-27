"""C287: an instance as a default is refused: Python makes it once, and every object shares it."""

from dataclasses import dataclass


class Plain:
    def __init__(self, v: int) -> None:
        self.v: int = v


@dataclass
class Holder:
    p: Plain = Plain(5)


def main() -> None:
    h: Holder = Holder()
    h.p.v = 6
    print(Holder().p.v)


if __name__ == "__main__":
    main()
