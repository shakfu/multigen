"""C633: *fs: Callable, and a lambda in a conditional expression."""

from typing import Callable


def show_all(*fs: Callable[[], str]) -> None:
    for f in fs:
        print(f())


def pick(fs: list[Callable[[], str]], i: int) -> Callable[[], str]:
    return fs[i] if i < len(fs) else lambda: "none"


def one() -> str:
    return "1"


show_all(one, lambda: "2")
print(pick([one], 0)(), pick([one], 3)())
