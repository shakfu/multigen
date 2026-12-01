"""C12: __init__ with a local and a loop runs in full."""


class Acc:
    def __init__(self, n: int) -> None:
        total: int = 0
        for i in range(n):
            total += i
        self.total = total
        self.big = total > 5


def main() -> int:
    a: Acc = Acc(5)
    print(a.total)
    print(a.big)
    return 0


if __name__ == "__main__":
    main()
