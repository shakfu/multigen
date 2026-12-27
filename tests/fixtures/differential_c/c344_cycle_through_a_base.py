"""C344: a cycle through a field of the base class, whose class alone could form none."""


class Base:
    def __init__(self) -> None:
        self.tag = 0


class Link(Base):
    def __init__(self, other: Base | None) -> None:
        super().__init__()
        self.other: Base | None = other
        self.peers: list[Base] = []


class Plain(Base):
    def __init__(self, s: str) -> None:
        super().__init__()
        self.s = s


def make(n: int) -> int:
    a = Link(None)
    b = Link(a)
    a.other = b
    a.peers.append(b)
    a.peers.append(Plain("p" + str(n)))
    b.peers.append(a)
    return len(a.peers)


def main() -> None:
    t = 0
    for i in range(3000):
        t += make(i)
    print(t)


if __name__ == "__main__":
    main()
