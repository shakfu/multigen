"""C454: sys.argv as a list, output on stderr, and the exit status."""

import sys


def show(names: list[str]) -> None:
    for i, a in enumerate(names):
        print(i, a)


def main() -> None:
    print(len(sys.argv))
    show(sys.argv[1:])
    args = sys.argv[1:]
    print(args, int(sys.argv[2]) + 1, sys.argv[-1])
    for a in sys.argv[1:]:
        print(a.upper())
    if len(sys.argv) < 9:
        print("usage: prog x", file=sys.stderr)
    sys.stderr.write("bye\n")
    sys.exit(3)


if __name__ == "__main__":
    main()
