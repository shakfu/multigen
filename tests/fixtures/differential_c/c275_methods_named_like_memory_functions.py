"""C275: methods whose names the generated memory functions once took."""


class Node:
    def __init__(self, v: int) -> None:
        self.v: int = v
        self.next: "Node" = self

    def traverse(self) -> int:
        return self.next.v

    def destroy(self) -> None:
        self.v = 0

    def cyclic(self) -> bool:
        return self.next.next.v == self.v


def main() -> None:
    a: Node = Node(1)
    b: Node = Node(2)
    a.next = b
    b.next = a
    print(a.traverse(), a.cyclic())
    a.destroy()
    print(a.v)


if __name__ == "__main__":
    main()
