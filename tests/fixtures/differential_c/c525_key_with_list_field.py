"""C525: refused: a frozen dataclass with a list field cannot be hashed."""

from dataclasses import dataclass


@dataclass(frozen=True)
class P:
    xs: list[int]


def main() -> None:
    try:
        print(len({P([1])}))
    except TypeError as e:
        print(e)


if __name__ == "__main__":
    main()
