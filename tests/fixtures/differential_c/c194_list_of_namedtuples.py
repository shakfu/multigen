"""C194: a list of NamedTuples."""

from typing import NamedTuple


class N(NamedTuple):
    x: int


def main() -> None:
    ns: list[N] = [N(1)]
    print(ns[0].x)


if __name__ == "__main__":
    main()
