"""C598: Counter and defaultdict == dict, and values() of a defaultdict of sets."""

from collections import Counter, defaultdict


def _ints() -> defaultdict[str, int]:
    return defaultdict(int)


def main() -> None:
    c = Counter("abca")
    print(c == {"a": 2, "b": 1, "c": 1}, c == Counter("caab"), {"a": 2} == c, c != {})
    d: defaultdict[str, int] = defaultdict(int)
    d["x"] += 1
    print(d == {"x": 1}, d == {}, d != {"x": 2})
    s: defaultdict[str, set[int]] = defaultdict(set)
    s["a"].add(1)
    s["b"] |= {4, 5}
    print(s == {"a": {1}, "b": {5, 4}}, sorted(s["b"]), len(s.values()), {k: sorted(v) for k, v in s.items()})
    s.update({"z": {9}})
    print(sorted(s.keys()), sorted(s.pop("z")), s.get("q", set()) == set(), "q" in s)
    for k, v in s.items():
        v.add(100)
        print(k, sorted(v))
    n: defaultdict[str, dict[str, int]] = defaultdict(dict)
    n["a"]["b"] = 1
    n["a"]["b"] += 4
    n["c"].update({"r": 2})
    print(n, dict(n), n == {"a": {"b": 5}, "c": {"r": 2}}, sorted(n.items()), n["zz"])
    print([list(v.values()) for v in n.values()], n.setdefault("k", {"i": 1}), n.pop("k"))
    m: defaultdict[str, defaultdict[str, int]] = defaultdict(_ints)
    m["p"]["q"] += 1
    print(m["p"], m["p"] == {"q": 1})
    ls: dict[str, Counter[str]] = {"a": Counter("xx")}
    ls["a"].update("xy")
    print(ls, ls["a"]["x"], ls["a"] == {"x": 3, "y": 1})


if __name__ == "__main__":
    main()
