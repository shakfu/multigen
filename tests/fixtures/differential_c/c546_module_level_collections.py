from collections import Counter, defaultdict, deque

SEEN: defaultdict[str, set[int]] = defaultdict(set)
LOG: deque[str] = deque(maxlen=2)


def note(name: str, n: int) -> None:
    SEEN[name].add(n)
    LOG.append(name)


def score(c: Counter[str]) -> int:
    return sum(n * n for n in c.values())


def common(a: str, b: str) -> int:
    return sum((Counter(a) & Counter(b)).values())


def main() -> None:
    for i, w in enumerate(["x", "y", "x", "z"]):
        note(w, i)
    for k, s in SEEN.items():
        print(k, sorted(s), len(s))
    print({k: len(s) for k, s in SEEN.items()}, [sum(s) for s in SEEN.values()])
    print(list(LOG), LOG, LOG.maxlen, len(LOG) == LOG.maxlen)
    print("x" in SEEN, SEEN.get("x", set()) == {0, 2}, sorted(SEEN.pop("y")))
    print(score(Counter("hello")), common("banana", "bandana"))
    pos: defaultdict[tuple[int, int], int] = defaultdict(int)
    pos[(1, 2)] += 3
    pos[1, 2] += 1
    pos[0, 0] -= 1
    print(pos, pos[(5, 5)], max(pos.values()))
    for (a, b), n in pos.items():
        print(a, b, n)
    pairs = Counter(zip(list("abca"), list("bcab")))
    print(pairs.most_common(1))
    print(sorted(pos.items()), sorted(pos.items(), key=lambda kv: -kv[1]))
    best = max(pos.items(), key=lambda kv: kv[1])
    print(best)
    q: deque[tuple[str, int]] = deque([("a", 1)])
    q.append(("b", 2))
    while q:
        name, n = q.popleft()
        print(name, n)
        if n < 3:
            q.appendleft((name + "!", n + 2))
    d = defaultdict(int, {"a": 1})
    d.update({"b": 2})
    d["c"] = d["a"] + d["b"]
    print(d, d.setdefault("q", 9), d.pop("a"), d.copy())
    print(f"{d} {len(d)} {Counter('aab')} {deque([1])}")
    try:
        d.pop("nope")
    except KeyError as e:
        print("KeyError", e)
    x = Counter("abcab")
    x["d"] = 7
    ks = [k for k, v in x.most_common() if v > 1]
    print(ks, x.most_common()[-1], x.most_common()[:-3:-1])
    y = x
    y["a"] += 100
    print(x["a"], x is y)
    if x:
        print("some")


if __name__ == "__main__":
    main()
