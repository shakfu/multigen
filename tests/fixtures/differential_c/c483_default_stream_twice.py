"""C483: the default stream of a function called twice, whose first call leaves lines unread."""

import sys
from typing import TextIO


def nums(f: TextIO = sys.stdin) -> int:
    try:
        return len([int(x) for x in f])
    except ValueError:
        return -1


def main() -> None:
    print(nums(), nums())


main()
