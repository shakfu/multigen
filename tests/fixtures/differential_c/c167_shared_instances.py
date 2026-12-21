"""C167: class instances are shared objects: a change through one name, field or parameter shows in all."""


class Counter:
    def __init__(self, n: int) -> None:
        self.n = n

    def bump(self) -> None:
        self.n += 1


class Pair:
    def __init__(self, left: Counter, right: Counter) -> None:
        self.left = left
        self.right = right

    def bump_both(self) -> None:
        self.left.bump()
        self.right.bump()

    def total(self) -> int:
        return self.left.n + self.right.n


def reset(c: Counter) -> None:
    c.n = 0


def swap_in(c: Counter) -> Counter:
    c = Counter(100)
    return c


def main() -> int:
    a: Counter = Counter(1)
    p: Pair = Pair(a, a)
    p.bump_both()
    print(a.n, p.total(), p.left is p.right)
    b: Counter = a
    b.bump()
    print(a.n, b.n, a is b, a == b)
    reset(p.right)
    print(a.n, p.left.n)
    other: Counter = swap_in(a)
    print(a.n, other.n, a == other)
    p.left = Counter(7)
    p.left.bump()
    print(p.total(), a.n)
    return 0


if __name__ == "__main__":
    main()
