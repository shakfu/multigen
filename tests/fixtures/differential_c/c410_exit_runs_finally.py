"""C410: an uncaught sys.exit(text) runs finally, passes `except Exception`, and ends with status 1."""

import sys


def check(n: int) -> int:
    if n < 0:
        sys.exit("negative: " + str(n))
    return n * 2


def main() -> None:
    try:
        print(check(3))
        print(check(-1))
    except Exception:
        print("not caught here")
    finally:
        print("finally")
    print("never")


if __name__ == "__main__":
    main()
