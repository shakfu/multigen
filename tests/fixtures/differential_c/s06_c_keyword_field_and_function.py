"""S6: C keywords as a field, parameter and function name."""


class Box:
    def __init__(self, char: int) -> None:
        self.char = char


def double(signed: int) -> int:
    return signed * 2


def main() -> int:
    b: Box = Box(4)
    print(double(b.char))
    return 0


if __name__ == "__main__":
    main()
