"""C582: instances in a dict of dicts, and a cycle through one."""

from dataclasses import dataclass


@dataclass
class P:
    x: int
    name: str


class Node:
    def __init__(self, name: str) -> None:
        self.name: str = name
        self.links: dict[str, dict[int, "Node"]] = {}


def main() -> None:
    d: dict[str, dict[int, P]] = {"a": {1: P(1, "x")}, "b": {}}
    d["b"][5] = P(5, "five")
    d["a"][1].x += 10
    print(d)
    p = d["a"][1]
    d["a"] = {}
    print(p, d, len(d["b"]))
    for k, inner in d.items():
        for i, q in inner.items():
            q.name = q.name + "!"
            print(k, i, q)
    print(d["b"] == {5: P(5, "five!")}, d == {"a": {}, "b": {5: P(5, "five!")}})
    for _ in range(3):
        a = Node("a")
        b = Node("b")
        a.links["to"] = {1: b}
        b.links["back"] = {1: a, 2: b}
        print(a.links["to"][1].links["back"][1].name)


if __name__ == "__main__":
    main()
