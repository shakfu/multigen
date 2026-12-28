from collections import Counter, defaultdict, deque

memo: defaultdict[int, int] = defaultdict(int)


def fib(n: int) -> int:
    if n < 2:
        return n
    if n in memo:
        return memo[n]
    memo[n] = fib(n - 1) + fib(n - 2)
    return memo[n]


class G:
    def __init__(self) -> None:
        self.adj: defaultdict[str, list[str]] = defaultdict(list)

    def add(self, a: str, b: str) -> None:
        self.adj[a].append(b)
        self.adj[b].append(a)

    def path(self, a: str, b: str) -> list[str]:
        q: deque[list[str]] = deque([[a]])
        seen = {a}
        while q:
            p = q.popleft()
            if p[-1] == b:
                return p
            for n in self.adj[p[-1]]:
                if n not in seen:
                    seen.add(n)
                    q.append(p + [n])
        return []

    def dfs(self, a: str, seen: set[str]) -> int:
        seen.add(a)
        return 1 + sum(self.dfs(n, seen) for n in self.adj[a] if n not in seen)


def main() -> None:
    print(fib(60), len(memo))
    g = G()
    for a, b in [("a", "b"), ("b", "c"), ("c", "d"), ("a", "e"), ("e", "d")]:
        g.add(a, b)
    print(g.path("a", "d"), g.path("a", "z"), len(g.adj))


main()
