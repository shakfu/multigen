"""C354: a subclass's __bool__() decides the truth of a value of the base class."""


class A:
    def __init__(self, n: int) -> None:
        self.n = n


class B(A):
    def __bool__(self) -> bool:
        return False


def main() -> None:
    a: A = B(1)
    if a:
        print("yes")
    else:
        print("no")


if __name__ == "__main__":
    main()
