"""C463: int() may stop the comprehension early, and C would have read every line."""

import sys


def main() -> None:
    try:
        xs = [int(x) for x in sys.stdin]
    except ValueError:
        print(sys.stdin.readline())


main()
