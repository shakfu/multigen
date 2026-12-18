"""C62: return from inside a loop in __init__."""


class Acc:
    def __init__(self, xs: list[int], limit: int) -> None:
        self.total = 0
        self.seen = 0
        for x in xs:
            if x > limit:
                return None
            self.total += x
            self.seen += 1
        self.seen = -self.seen


def main() -> int:
    a: Acc = Acc([1, 2, 9, 3], 5)
    print(a.total, a.seen)
    b: Acc = Acc([1, 2], 5)
    print(b.total, b.seen)
    return 0


if __name__ == "__main__":
    main()
