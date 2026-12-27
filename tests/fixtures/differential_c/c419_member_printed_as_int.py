"""C419: a function that prints its int parameter would show the value of a member that has its own __str__."""

from enum import IntEnum


class Level(IntEnum):
    TOP = 4

    def __str__(self) -> str:
        return "~" + self.name


def show(n: int) -> None:
    print(n)


def main() -> None:
    show(Level.TOP)


if __name__ == "__main__":
    main()
