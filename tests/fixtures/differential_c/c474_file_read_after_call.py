"""C474: the caller reads the lines that int() left unread; C would have read every line."""

from typing import TextIO


def total(f: TextIO) -> int:
    return sum(int(x) for x in f)


def main() -> None:
    with open("c474.py") as f:
        try:
            print(total(f))
        except ValueError:
            print(f.readline())


main()
