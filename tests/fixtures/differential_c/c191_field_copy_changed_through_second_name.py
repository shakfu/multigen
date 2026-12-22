"""C191: a field copied to a local, then resized through another name for the instance; it printed 0."""


class B:
    def __init__(self) -> None:
        self.items: list[int] = []


def main() -> None:
    a: B = B()
    b: B = a
    ys: list[int] = a.items
    b.items.append(1)
    print(len(ys))


if __name__ == "__main__":
    main()
