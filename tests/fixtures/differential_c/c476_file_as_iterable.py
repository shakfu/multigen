"""C476: a file given to a parameter that takes any iterable."""

from typing import Iterable


def w(xs: Iterable[str]) -> int:
    return len([x for x in xs])


def main() -> None:
    with open("r1.py") as f:
        print(w(f))


main()
