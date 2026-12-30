"""A chained comparison whose operand is a call, in a class that has a base."""


class Named:
    def __init__(self, name: str) -> None:
        self.name = name


class Discount(Named):
    def __init__(self, name: str, part: float) -> None:
        super().__init__(name)
        if not (0.0 <= float(part) < 1.0):
            raise ValueError(f"{name}: {part}")
        self.__part = part

    def between(self, low: int, high: int) -> bool:
        return low <= len(self.name) <= high and self.__part >= 0.0


def main() -> None:
    print(Discount("spring", 0.25).between(1, 6), Discount("spring", 0.0).between(7, 9))
    try:
        Discount("summer", 1.5)
    except ValueError as e:
        print(e)


if __name__ == "__main__":
    main()
