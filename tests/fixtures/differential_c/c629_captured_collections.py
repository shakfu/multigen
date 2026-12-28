"""C629: nested functions change a Counter, deque, defaultdict, tuple and set."""

from collections import Counter, defaultdict, deque


def main() -> None:
    c: Counter[str] = Counter()
    q: deque[int] = deque()
    d: defaultdict[str, list[int]] = defaultdict(list)
    t = (1, "a")
    s = {1, 2}

    def go(n: int) -> None:
        nonlocal q, t, s
        c["x"] += n
        q.append(n)
        if len(q) > 2:
            q = deque([0])
        d["k"].append(n)
        t = (n, t[1] + "b")
        s = s | {n}

    for i in range(5):
        go(i)
    print(c, q, dict(d), t, sorted(s))


main()
