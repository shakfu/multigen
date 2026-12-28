"""C482: the second call reads the lines that int() left unread in the first."""

import sys


def nums() -> list[int]:
    try:
        return [int(x) for x in sys.stdin]
    except ValueError:
        return []


def main() -> None:
    for i in range(3):
        print(len(nums()))


main()
