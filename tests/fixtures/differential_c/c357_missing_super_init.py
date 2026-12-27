"""C357: a subclass's constructor that skips the base's leaves its fields unset."""


class A:
    def __init__(self) -> None:
        self.x = 1


class B(A):
    def __init__(self) -> None:
        self.y = 2


def main() -> None:
    print(B().y)


if __name__ == "__main__":
    main()
