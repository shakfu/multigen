"""C270: while sort() computes its keys the list is empty, and it is whole again if a key raises."""


class Shelf:
    def __init__(self) -> None:
        self.books: list[str] = ["b" + str(1), "a", "ccc"]

    def size(self, w: str) -> int:
        return len(self.books) * 100 + len(w)

    def order(self) -> None:
        self.books.sort(key=lambda w: self.size(w))


def main() -> int:
    xs: list[int] = [3, 1, 2, 3]
    ys: list[int] = xs
    xs.sort(key=lambda x: ys.count(x) * 100 + x)
    print(xs, ys)
    s: Shelf = Shelf()
    s.order()
    print(s.books)
    try:
        xs.sort(key=lambda x: 10 // (x - 2))
    except ZeroDivisionError:
        print("restored", xs, len(ys))
    words: list[str] = ["7", "x" + str(5), "3"]
    try:
        words.sort(key=int)
    except ValueError:
        print("restored", words)
    try:
        print(sorted(words, key=lambda w: int(w)))
    except ValueError:
        print("caught", words)
    try:
        xs.sort(key=lambda x: xs[0])
    except IndexError:
        print("empty", xs)
    return 0


if __name__ == "__main__":
    main()
