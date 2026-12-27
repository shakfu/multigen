"""C363: assigning on an instance leaves the class attribute as it was."""


class T:
    count = 0
    label: str = "none"

    def bump(self) -> int:
        self.count += 1
        return self.count

    def name(self, s: str) -> None:
        self.label = s


class U(T):
    def __init__(self, k: int) -> None:
        self.k = k


def main() -> None:
    a = T()
    b = T()
    a.bump()
    a.bump()
    b.name("bb")
    print(a.count, b.count, a.label, b.label, T.count, T.label)
    u: T = U(3)
    print(u.bump(), u.label)


if __name__ == "__main__":
    main()
