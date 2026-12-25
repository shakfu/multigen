"""C254: comprehensions over a dict, its views, a call's result and an element."""


def words() -> list[str]:
    return ["b", "a"]


def main() -> int:
    d: dict[str, int] = {"b": 2, "a": 1, "c": 3}
    print([k for k in d], [k + "!" for k in d if d[k] > 1], [v * 2 for v in d.values()], [k for k in d.keys()])
    print({k: v + 1 for k, v in d.items()}, {k: 1 for k in d}, {v: v for v in d.values()})
    print(len({k for k in d}), len({v % 2 for v in d.values()}), len({k for k, v in d.items() if v > 1}))
    print(sum(d[k] for k in d), max(len(k) for k in d), sorted(k for k in d), sum(v for v in d.values()))
    print([w + w for w in words()], [w for w in "x y".split()], {w: len(w) for w in words()})
    t: dict[int, list[int]] = {}
    t[1] = [1, 2]
    t[4] = [3]
    print([len(r) for r in t.values()], [k for k in t if len(t[k]) > 1], [x * 2 for x in t[1]])
    return 0


if __name__ == "__main__":
    main()
