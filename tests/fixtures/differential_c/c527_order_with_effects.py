"""C527: refused: sorted() calls a __lt__() that prints."""


class A:
    def __init__(self, x: int) -> None:
        self.x = x

    def __lt__(self, o: "A") -> bool:
        print("lt")
        return self.x < o.x


def main() -> None:
    print(A(1) < A(2))
    print(len(sorted([A(2), A(1)])))


if __name__ == "__main__":
    main()
