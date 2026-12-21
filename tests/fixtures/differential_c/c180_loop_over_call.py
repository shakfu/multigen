"""C180: for loops over a function's, a method's and a builtin's result."""


class Bag:
    def __init__(self) -> None:
        self.items: list[int] = [3, 1, 2]

    def doubled(self) -> list[int]:
        return [x * 2 for x in self.items]

    def total(self) -> int:
        t: int = 0
        for x in self.doubled():
            t += x
        return t


def evens(n: int) -> list[int]:
    return [i for i in range(n) if i % 2 == 0]


def names() -> dict[str, int]:
    d: dict[str, int] = {"a": 1, "b": 2}
    return d


def main() -> None:
    text: str = "The quick brown fox"
    for w in text.lower().split():
        print(w, len(w))
    for e in evens(7):
        print(e)
    else:
        print("done")
    b: Bag = Bag()
    print(b.total())
    xs: list[int] = [5, 3, 9]
    for x in sorted(xs):
        print(x)
    for k in names():
        print(k)
    i: int = 0
    while i < 2:
        for e in evens(3):
            print(i, e)
        i += 1


if __name__ == "__main__":
    main()
