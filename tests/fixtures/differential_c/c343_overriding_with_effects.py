"""C343: operands are evaluated in order when only an override has effects."""


class A:
    def __init__(self) -> None:
        self.k = 0

    def next(self) -> int:
        return 1


class B(A):
    def next(self) -> int:
        self.k += 1
        print("next", self.k)
        return self.k


def pair(a: int, b: int) -> int:
    return a * 10 + b


def main() -> None:
    a: A = B()
    print(pair(a.next(), a.next()), a.next() - a.next())
    xs = [a.next(), a.next()]
    print(xs, a.k, {a.next(): a.next()})
    xs[a.next() - 7] = a.next()
    print(xs)


if __name__ == "__main__":
    main()
