"""C400: a guard that does more than call main(), whose result is the exit code."""

import sys


def main() -> None:
    print("m")


def main_code() -> int:
    return 4


def run(n: int) -> bool:
    main()
    return n > 1


if __name__ == "__main__":
    k = 3
    if run(k):
        print("yes")
    sys.exit(k + main_code())
