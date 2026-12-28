"""C684: NamedTuples in a deque, a defaultdict, *args and **kwargs."""

from typing import NamedTuple


from collections import deque, defaultdict


class A(NamedTuple):
    x: int
    s: str


q: deque[A] = deque([A(1, "a")])
q.append(A(2, "b"))
n, s = q.popleft()
print(n, s, q)
d: defaultdict[str, list[A]] = defaultdict(list)
d["k"].append(A(1, "z"))
print(d["k"])


def g(*xs: A, **kw: A) -> int:
    return len(xs) + len(kw) + sum(x.x for x in xs)


print(g(A(1, ""), A(2, ""), k=A(3, "")))
