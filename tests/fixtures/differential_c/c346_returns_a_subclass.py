"""C346: an override may return a subclass of what the base returns."""


class A:
    def clone(self) -> "A":
        return A()

    def name(self) -> str:
        return "A"


class B(A):
    def clone(self) -> "B":
        return B()

    def name(self) -> str:
        return "B"

    def only(self) -> int:
        return 4


def main() -> None:
    xs: list[A] = [A(), B()]
    print([x.clone().name() for x in xs])
    print(B().clone().only())


if __name__ == "__main__":
    main()
