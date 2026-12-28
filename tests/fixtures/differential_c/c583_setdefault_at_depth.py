"""C583: setdefault(), get(), pop() and += at the third level of a dict."""


def group(words: list[str]) -> dict[str, dict[int, list[str]]]:
    out: dict[str, dict[int, list[str]]] = {}
    for w in words:
        out.setdefault(w[0], {}).setdefault(len(w), []).append(w)
    return out


def main() -> None:
    g = group(["apple", "ant", "bee", "bat", "ape", "cat"])
    print(g)
    print(g["a"][3], g["a"][3][1], len(g["b"][3]))
    print(g.get("z", {}), g.get("a", {}).get(5, []))
    x = g.pop("c")
    print(x, "c" in g, 3 in g["a"])
    g["a"].pop(3)
    del g["b"][3]
    print(g)
    g.update({"n": {1: ["q"]}})
    g["n"][1] += ["r", "s"]
    g["n"][1][0] = "zz"
    print(g, list(g.keys()), list(g.values()))
    for v in g.values():
        v[9] = ["nine"]
    print(g)
    try:
        print(g["n"][77])
    except KeyError as e:
        print("missing", e)
    try:
        g["none"][1] = []
    except KeyError as e:
        print("missing", e)


if __name__ == "__main__":
    main()
