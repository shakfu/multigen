"""C472: truth of effects: arguments and operands that read one file run in order."""

from typing import TextIO


def word(f: TextIO) -> str:
    return f.readline().strip()


def put(f: TextIO, s: str) -> int:
    return f.write(s)


def main() -> None:
    with open("c472.txt", "w") as f:
        print(put(f, "a\n") + put(f, "bb\n") * 10, put(f, "c\nd\ne\nf\ng\n"))
    with open("c472.txt") as f:
        print(word(f) + word(f), word(f), [word(f), word(f)])
        d = {word(f): word(f)}
        print(d, f"{word(f)}|")


main()
