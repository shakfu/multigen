"""C172: a method resizes a field while a local holds a copy of its header."""


class Bag:
    def __init__(self) -> None:
        self.items: list[int] = []

    def add(self, x: int) -> None:
        self.items.append(x)

    def get(self) -> list[int]:
        return self.items


def grow(b: Bag) -> None:
    b.items.append(7)


def main() -> int:
    b = Bag()
    b.add(1)
    ys = b.items
    b.add(2)
    print(ys, b.items)
    return 0


if __name__ == "__main__":
    main()
