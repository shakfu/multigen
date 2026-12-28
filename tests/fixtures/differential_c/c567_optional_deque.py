from collections import Counter, defaultdict, deque
from typing import Optional


def f(q: Optional[deque[int]] = None) -> int:
    if q is None:
        q = deque([7])
    return q.pop()


def g(q: "deque[int] | None") -> int:
    return len(q) if q is not None else -1


def main() -> None:
    print(f(), f(deque([1, 2])), g(None), g(deque([1])))


main()
