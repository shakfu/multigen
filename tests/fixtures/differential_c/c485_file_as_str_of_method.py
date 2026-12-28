"""C485: a file given to a method that takes a str, where another class has one that takes a file."""

from typing import TextIO


class A:
    def load(self, f: TextIO) -> str:
        return f.read()


class B:
    def load(self, f: str) -> str:
        return f


def main() -> None:
    with open("d4.txt", "w") as f:
        f.write("t")
    with open("d4.txt") as f:
        print(B().load(f))


main()
