"""C362: counters, registries and strings shared by all instances."""


class Node:
    next_id: int = 0
    registry: "dict[str, Node]" = {}
    log: list[str] = []
    last: "Node | None" = None
    prefix: str = "n"

    def __init__(self, name: str) -> None:
        self.id = Node.next_id
        Node.next_id += 1
        self.name = Node.prefix + name
        Node.registry[name] = self
        Node.last = self
        self.log.append(name)

    @classmethod
    def total(cls) -> int:
        return cls.next_id + len(cls.registry)

    @classmethod
    def reset(cls) -> None:
        cls.next_id = 100
        cls.registry.clear()
        cls.prefix = cls.prefix + "x"

    @staticmethod
    def find(name: str) -> "Node | None":
        return Node.registry[name] if name in Node.registry else None


def main() -> None:
    a = Node("a")
    b = Node("b")
    print(a.id, b.id, Node.next_id, Node.total(), a.total(), Node.log, b.log, a.name)
    f = Node.find("a")
    print(f is a, Node.find("zz") is None)
    if Node.last is not None:
        print(Node.last.name)
    Node.reset()
    c = Node("c")
    print(c.id, c.name, sorted(Node.registry), Node.total())
    for k in Node.registry:
        print(k, Node.registry[k].name)
    Node.last = None
    print(Node.last is None)


if __name__ == "__main__":
    main()
