"""C593: one dict held twice, `is`, and a dict that outlives its entry."""


def main() -> None:
    d: dict[str, dict[str, int]] = {"a": {"x": 1}}
    try:
        for k in d["a"]:
            d["a"][k + "1"] = 2
    except RuntimeError as e:
        print("changed", e)
    print(d)
    inner = d["a"]
    d["a"] = {"new": 1}
    inner["old"] = 3
    print(d, inner)
    del d["a"]
    print(d, inner, len(d) == 0)
    shared = {"s": 1}
    f = {"p": shared, "q": shared}
    f["p"]["s"] = 2
    print(f, f["p"] is f["q"], f["p"] == f["q"], shared)
    x = [shared, shared]
    x[0]["t"] = 4
    print(x, x == [shared, {"s": 2, "t": 4}], x[0] is x[1])
    d["n"] = {}
    row = d["n"]
    for i in range(20):
        d["k" + str(i)] = {"i": i}
        row["r" + str(i)] = i
    print(len(d), sum(row.values()), d["n"] == row, d["k19"])
    y = {"a": 1} if len(d) > 3 else {}
    z = d["n"] or {}
    print(y, z)
    print("full" if d["n"] else "empty")


if __name__ == "__main__":
    main()
