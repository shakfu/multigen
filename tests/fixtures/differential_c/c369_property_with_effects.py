"""C369: properties and class methods with effects run left to right."""


class T:
    n: int = 0

    @property
    def tick(self) -> int:
        T.n += 1
        return T.n

    @classmethod
    def next(cls) -> int:
        cls.n += 10
        return cls.n


def f(a: int, b: int) -> int:
    return a * 100 + b


def main() -> None:
    t = T()
    print(f(t.tick, t.tick), t.tick - t.tick, T.n)
    print(T.n + T.next() + T.n, f(T.next(), T.n))
    xs = [T.n, T.next(), T.n]
    print(xs)


if __name__ == "__main__":
    main()
