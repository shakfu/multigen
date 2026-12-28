"""C468: files as parameters, and with over several files."""

import sys
from typing import TextIO


def count(f: TextIO) -> int:
    n = 0
    for line in f:
        n += len(line.split())
    return n


def header(f: TextIO) -> str:
    return f.readline().strip()


def body(f: TextIO) -> list[list[str]]:
    return [line.strip().split(",") for line in f]


def report(rows: list[list[str]], out: TextIO = sys.stdout, *, end: str = "\n") -> None:
    for row in rows:
        print(" | ".join(row), file=out, end=end)
    note(out)


def note(out: TextIO) -> None:
    out.write("-- end\n")
    out.flush()


def copy(src: TextIO, dst: TextIO) -> int:
    n = 0
    for i, line in enumerate(src, 1):
        dst.write(f"{i}: {line}")
        n += 1
    return n


def main() -> None:
    with open("c468a.txt", "w") as a, open("c468b.txt", "w") as b:
        a.write("name,qty\nx,1\ny,2\n")
        b.write("one two\nthree\n")
        print("both", file=b)
    with open("c468a.txt") as f:
        head = header(f)
        rows = body(f)
    print(head)
    report(rows)
    report(rows, sys.stdout)
    report(rows, end="; ")
    with open("c468a.txt") as src, open("c468c.txt", "w") as dst, open("c468b.txt") as more:
        print(copy(src, dst), copy(dst=dst, src=more))
    with open("c468c.txt") as f:
        print(f.read(), end="")
    with open("c468b.txt") as f:
        print(header(f), count(f))
    print(count(sys.stdin))


main()
