"""C480: a file given to a function after its with block."""

from typing import TextIO


def g(f: TextIO) -> None:
    print(f.read())


def main() -> None:
    with open("r1.py") as f:
        pass
    g(f)


main()
