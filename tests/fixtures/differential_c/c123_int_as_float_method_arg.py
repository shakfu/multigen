"""C123: an int passed to a float method parameter is refused."""


class A:
    def __init__(self) -> None:
        self.t = 0.5

    def put(self, v: float) -> float:
        return v


def main() -> int:
    a: A = A()
    print(a.put(2))
    return 0


if __name__ == "__main__":
    main()
