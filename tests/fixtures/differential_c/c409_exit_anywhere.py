"""C409: sys.exit() and SystemExit in functions, methods, try and finally."""

import sys
from typing import NoReturn


class Stack:
    def __init__(self) -> None:
        self.xs: list[str] = []

    def pop(self) -> str:
        if not self.xs:
            print("empty")
            sys.exit(3)
        return self.xs.pop()


def die(text: str) -> NoReturn:
    print(text)
    sys.exit(4)


def pick(n: int) -> str:
    if n == 1:
        return "one"
    die("bad " + str(n))


def codes(n: int) -> None:
    if n == 0:
        sys.exit()
    if n == 1:
        sys.exit(None)
    if n == 2:
        sys.exit(True)
    if n == 3:
        sys.exit(-1)
    if n == 4:
        raise SystemExit
    if n == 5:
        raise SystemExit("text")
    if n == 6:
        sys.exit(n * 100)
    if n == 7:
        exit("")
    pick(n)


def main() -> None:
    for i in range(9):
        try:
            codes(i)
        except SystemExit as e:
            print("caught", i, e, str(e) == "", f"[{e}]")
    for i in range(3):
        try:
            try:
                codes(5)
            finally:
                print("cleanup", i)
        except (ValueError, SystemExit) as e:
            print(e)
    try:
        codes(3)
    except:
        print("bare")
    s = Stack()
    s.xs.append("a")
    print(s.pop())
    print(s.pop())


if __name__ == "__main__":
    main()
