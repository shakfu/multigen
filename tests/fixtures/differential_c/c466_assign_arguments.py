"""C466: sys.argv given another list."""

import sys


def main() -> None:
    sys.argv = ["a"]
    print(len(sys.argv))


main()
