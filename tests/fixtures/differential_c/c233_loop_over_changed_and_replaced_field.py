class Queue:
    def __init__(self) -> None:
        self.items: list[int] = [1, 2]

    def restart(self) -> None:
        self.items.append(3)
        self.items = [9]


def main() -> None:
    q: Queue = Queue()
    for item in q.items:
        if item == 1:
            q.restart()
        print(item)


if __name__ == "__main__":
    main()
