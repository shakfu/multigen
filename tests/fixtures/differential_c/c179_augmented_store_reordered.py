"""C179: op= whose right side changes the field that names the slot; Python read the slot first."""


class C:
    def __init__(self) -> None:
        self.xs: list[int] = [0, 0, 0]
        self.i: int = 0

    def step(self) -> int:
        self.i += 1
        return 10

    def run(self) -> None:
        self.xs[self.i] += self.step()
        print(self.xs)


def main() -> None:
    c: C = C()
    c.run()


if __name__ == "__main__":
    main()
