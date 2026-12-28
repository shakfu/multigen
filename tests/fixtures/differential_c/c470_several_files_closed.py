"""C470: an exception or a return leaves both files closed."""

from typing import TextIO


def first_bad(src: TextIO, log: TextIO) -> int:
    for i, line in enumerate(src):
        try:
            log.write(str(int(line)) + "\n")
        except ValueError as e:
            print("bad", e)
            return i
    return -1


def run() -> int:
    with open("c470.txt") as s, open("c470log.txt", "w") as g:
        return first_bad(s, g)


def total(f: TextIO) -> int:
    return sum(int(x) for x in f)


def missing() -> None:
    try:
        with open("c470.txt") as s, open("nowhere/x.txt", "w") as g:
            g.write(s.read())
    except OSError as e:
        print(e)
    for i in range(3):
        with open("c470.txt") as s, open("c470log.txt") as g:
            if i == 1:
                continue
            print(i, s.readline().strip(), g.readline().strip())
            if i == 2:
                break


def main() -> None:
    with open("c470.txt", "w") as f:
        f.write("1\n2\nx\n4\n")
    print(run())
    with open("c470log.txt") as f:
        print(f.read())
    try:
        with open("c470.txt") as f:
            print(total(f))
    except ValueError as e:
        print("total", e)
    missing()


main()
