"""C475: a function that writes, given a file opened for reading."""

from typing import TextIO


def w(f: TextIO) -> None:
    f.write("a")


def main() -> None:
    with open("r1.py") as f:
        w(f)


main()
