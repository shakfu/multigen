class B:
    def __init__(self) -> None:
        self.n = 0

    def __repr__(self) -> str:
        return f"B{self.n}"

    def up(self) -> int:
        self.n += 1
        return self.n


def main() -> None:
    b = B()
    print(b, b.up())
    xs = [1, 2]
    print(xs, xs.pop())


main()
