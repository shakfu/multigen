"""M7: a float returned from inside try in a method is not truncated."""


class C:
    def __init__(self, a: float) -> None:
        self.a: float = a

    def get(self) -> float:
        try:
            return self.a
        except ValueError:
            return 0.0


def main() -> int:
    c: C = C(2.5)
    print(c.get())
    return 0


if __name__ == "__main__":
    main()
