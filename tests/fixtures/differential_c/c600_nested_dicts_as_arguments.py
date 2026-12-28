"""C600: dicts held by a dict as arguments, in zip(), and past a missing key."""


def total(*parts: dict[str, int]) -> int:
    return sum(sum(p.values()) for p in parts)


def main() -> None:
    d = {"a": {"x": 1, "y": 2}, "b": {"x": 5, "z": 6}}
    print(total(d["a"], d["b"]), total(*list(d.values())), " ".join(list(d["a"])), " ".join(sorted(d["b"])))
    for p, q in zip(list(d["a"]), list(d["b"])):
        print(p, q)
    for i, k in enumerate(list(d["b"])):
        print(i, k)
    print(min(d["b"].values()), any(v > 5 for v in d["b"].values()))
    print(sorted(set(d["a"]) | set(d["b"])))
    try:
        d["a"]["x"] = d["q"]["x"]
    except KeyError as e:
        print("err", e)
    try:
        d["q"]["x"] += 1
    except KeyError as e:
        print("err", e)
    a, b = list(d.values())
    print(a, b)
    x = [d["a"]] * 2
    x[0]["n"] = 0
    print(x)
    w = [d["a"], *x[1:]]
    print(len(w), w[0] is w[1])
    lam = sorted(d, key=lambda k: -d[k]["x"])
    print(lam)
    with_sets = [set(row) for row in d.values()]
    print([sorted(s) for s in with_sets])
    del d["a"]["n"], d["b"]
    print(d)
    s = str(d) + repr(d["a"])
    print(s, f"{d['a']['x']:>3}|{d['a']}")


if __name__ == "__main__":
    main()
