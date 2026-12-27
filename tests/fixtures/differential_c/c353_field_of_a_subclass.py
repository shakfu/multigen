"""C353: a field that only a subclass has needs isinstance() first."""


class A:
    pass


class B(A):
    def __init__(self) -> None:
        self.v = 1


def main() -> None:
    xs: list[A] = [B()]
    print(xs[0].v)


if __name__ == "__main__":
    main()
