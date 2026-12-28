"""C451: sys.stdin by line, with enumerate() and as a whole. CPython leaves its line ends as they are."""

import sys


def main() -> None:
    count: int = 0
    first = sys.stdin.readline()
    print(repr(first))
    for line in sys.stdin:
        line = line.rstrip("\n")
        if line == "skip":
            continue
        if line == "stop":
            break
        count += len(line.split())
        print(line)
    else:
        print("all")
    print(count)
    for i, line in enumerate(sys.stdin, start=5):
        if i == 6:
            continue
        print(i, line, end="")
    else:
        print("done", i, repr(line))
    print(repr(sys.stdin.read()), repr(sys.stdin.readline()))


main()
