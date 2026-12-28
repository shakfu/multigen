"""C471: names, recursion, defaults and nesting around file parameters."""

from __future__ import annotations

import sys
import typing as t
from typing import TextIO as Text


def echo(stdin: Text, stdout: Text, /, *, log: t.TextIO = sys.stderr) -> None:
    for line in stdin:
        stdout.write(line)
        print("log", line.strip(), file=log)


def down(file: Text, n: int) -> int:
    if n == 0:
        return len(file.readline())
    print(n, file.readline().strip())
    return down(file, n - 1) + 1


def unused(f: Text) -> str:
    return "unused"


def pick(long: Text, short: "Text") -> str:
    return long.readline().strip() + short.readline().strip()


def careful(f: Text) -> int:
    try:
        return int(f.readline())
    except ValueError:
        return -1
    finally:
        print("left", f.read().split())


def find(paths: list[str], word: str) -> int:
    for p in paths:
        with open(p) as f, open("c471log.txt", "a") as g:
            for i, line in enumerate(f, 1):
                print(p, i, file=g)
                if word in line:
                    return i
    return 0


with open("c471a.txt", "w") as a, open("c471b.txt", "w") as b, open("c471log.txt", "w") as c:
    a.write("c471b.txt\n5\nx\n")
    b.write("p\nq\nr\ns\n")
    print(unused(a), unused(sys.stdin), unused(f=c))
with open("c471a.txt") as f, open(f.readline().strip()) as g:
    print(pick(f, g), pick(g, f))
    print(down(g, 1))
with open("c471a.txt") as f:
    echo(f, sys.stdout)
with open("c471a.txt") as f:
    echo(f, sys.stdout, log=sys.stdout)
with open("c471a.txt") as f:
    print(careful(f))
print(find(["c471a.txt", "c471b.txt"], "q"), find([], "q"))
with open("c471log.txt") as f:
    print(f.read())
if __name__ == "__main__":
    echo(sys.stdin, sys.stdout)
