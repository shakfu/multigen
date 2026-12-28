"""C478: a function that both reads and writes a file."""

from typing import TextIO


def g(f: TextIO) -> None:
    f.write(f.read())


def main() -> None:
    with open("r1.py") as f:
        g(f)


main()
