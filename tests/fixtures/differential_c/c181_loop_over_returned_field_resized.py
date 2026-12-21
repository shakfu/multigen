"""C181: a loop over a returned field while the body resizes that field."""


class Bag:
    def __init__(self) -> None:
        self.items: list[int] = [1, 2]

    def get(self) -> list[int]:
        return self.items


def main() -> None:
    b: Bag = Bag()
    for x in b.get():
        if x < 3:
            b.items.append(x + 10)
    print(b.items)


if __name__ == "__main__":
    main()
