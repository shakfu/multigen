"""C193: a nested field copied, then resized by a method of another name for the outer object."""


class B:
    def __init__(self) -> None:
        self.items: list[int] = []

    def add(self, x: int) -> None:
        self.items.append(x)


class O:
    def __init__(self) -> None:
        self.inner: B = B()

    def push(self) -> None:
        self.inner.items.append(7)


def main() -> None:
    o: O = O()
    ys: list[int] = o.inner.items
    p: O = o
    p.push()
    print(len(ys))


if __name__ == "__main__":
    main()
