class Queue:
    def __init__(self) -> None:
        self.items: list[int] = [1, 2]
        self.rows: list[list[int]] = [[1], [2]]
        self.last: Item = Item(1)

    def restart(self) -> int:
        self.items = [7, 8]
        self.rows = [[7], [8]]
        self.last = Item(7)
        return 1


class Item:
    def __init__(self, size: int) -> None:
        self.size: int = size

    def grow(self, by: int) -> int:
        self.size += by
        return self.size


def main() -> None:
    q: Queue = Queue()
    q.items.append(q.restart())  # Python appends to the list q.items named before the call.
    print(q.items, q.rows, q.last.size)


if __name__ == "__main__":
    main()
