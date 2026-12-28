"""C477: a str given to a method that takes a file."""

from typing import TextIO


class C:
    def load(self, f: TextIO) -> None:
        print(f.read())


def main() -> None:
    C().load("abc")


main()
