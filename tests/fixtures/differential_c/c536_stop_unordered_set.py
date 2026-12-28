"""C536: stops: sorted() of a set whose __lt__() leaves two elements unordered."""


class T:
    def __init__(self, a: int, b: int) -> None:
        self.a = a
        self.b = b

    def __lt__(self, o: "T") -> bool:
        return self.a < o.a


def main() -> None:
    s = {T(1, 2), T(2, 5)}
    print([t.b for t in sorted(s)])
    s.add(T(1, 9))
    print(len(sorted(s)))


if __name__ == "__main__":
    main()
