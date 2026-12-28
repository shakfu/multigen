"""C473: a comprehension over stdin in a module that has no other list[str]."""

import sys


def main() -> None:
    print(sum([int(x) for x in sys.stdin]))


main()
