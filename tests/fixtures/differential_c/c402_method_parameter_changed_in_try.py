"""C402: a handler reads the parameters of a method that the try changed."""


class A:
    def __init__(self, n: int, s: str) -> None:
        try:
            n += 5
            s += "!"
            n = n // (n - n)
        except ZeroDivisionError:
            n += 1
        self.n = n
        self.s = s

    def bump(self, n: int, s: str, xs: list[int]) -> int:
        try:
            n += 5
            s = s + "?"
            xs = [n]
            n = n // (n - n)
        except ZeroDivisionError:
            n += 1
        print(s, xs, n)
        return n


def main() -> None:
    a = A(3, "x")
    print(a.n, a.s, a.bump(a.n, a.s, [1]))


if __name__ == "__main__":
    main()
