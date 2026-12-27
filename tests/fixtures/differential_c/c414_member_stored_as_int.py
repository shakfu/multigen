"""C414: a member in a list[int] would lose its repr."""

from enum import IntEnum


class Level(IntEnum):
    LOW = 1


def main() -> None:
    xs: list[int] = [Level.LOW]
    print(xs)


if __name__ == "__main__":
    main()
