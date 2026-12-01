"""M5: self.v is typed from the current class, not another class with a v."""


class A:
    def __init__(self, v: int) -> None:
        self.v: int = v


class B:
    def __init__(self, v: str) -> None:
        self.v: str = v

    def show(self) -> None:
        print(self.v)


def main() -> int:
    b: B = B("hi")
    b.show()
    return 0


if __name__ == "__main__":
    main()
