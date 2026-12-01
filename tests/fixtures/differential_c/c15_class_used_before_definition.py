"""C15: a method signature names a class defined later."""


class A:
    def __init__(self, n: int) -> None:
        self.n = n

    def get(self, b: "B") -> int:
        return b.val() + self.n


class B:
    def __init__(self, n: int) -> None:
        self.n = n

    def val(self) -> int:
        return self.n


def main() -> int:
    a: A = A(1)
    b: B = B(2)
    print(a.get(b))
    return 0


if __name__ == "__main__":
    main()
