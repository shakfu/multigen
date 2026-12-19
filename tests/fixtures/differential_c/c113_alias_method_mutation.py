"""C113: a mutating method called through a second name is refused."""


class Counter:
    def __init__(self) -> None:
        self.n = 0

    def bump(self) -> None:
        self.n += 1

    def get(self) -> int:
        return self.n


def main() -> int:
    a: Counter = Counter()
    b: Counter = a
    print(b.get())
    b.bump()
    print(a.get())
    return 0


if __name__ == "__main__":
    main()
