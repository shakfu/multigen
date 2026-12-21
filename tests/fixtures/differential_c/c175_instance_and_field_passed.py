"""C175: an instance and its field passed together; the callee resizes the field and reads the copy."""


class B:
    def __init__(self) -> None:
        self.items: list[int] = [0]


def f(b: B, ys: list[int]) -> None:
    b.items.append(1)
    print(ys)


def main() -> int:
    b = B()
    f(b, b.items)
    return 0


if __name__ == "__main__":
    main()
