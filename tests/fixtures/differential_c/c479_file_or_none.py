"""C479: a file parameter that may be None."""

from typing import TextIO, Optional


def w(f: Optional[TextIO] = None) -> None:
    print("a")


w()
