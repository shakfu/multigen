"""C452: input() and loops over sys.stdin in functions and methods, and EOFError."""

import sys


class Reader:
    def __init__(self) -> None:
        self.seen: list[str] = []

    def run(self) -> int:
        for line in sys.stdin:
            word = line.strip()
            if not word:
                continue
            self.seen.append(word)
        return len(self.seen)


def ask(n: int) -> int:
    v = int(input(n))
    return v * 2


def main() -> None:
    print(ask(3), ask(4))
    r = Reader()
    print(r.run(), r.seen)
    try:
        input([1, 2])
    except EOFError:
        print("eof")


if __name__ == "__main__":
    main()
