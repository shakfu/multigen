from collections import defaultdict


def main() -> None:
    t: defaultdict[str, defaultdict[str, int]] = defaultdict(lambda: defaultdict(int))
    t["a"]["x"] += 1
    t["a"]["y"] += 2
    t["b"]["x"] -= 1
    for k in t:
        for j in t[k]:
            print(k, j, t[k][j])
    print(len(t), sum(t["a"].values()), t["a"])
    u = defaultdict(lambda: defaultdict(list))
    u[1]["p"].append(2.5)
    u[1]["p"].append(3.5)
    u[2]["q"].append(1.0)
    for a, inner in u.items():
        for b, xs in inner.items():
            print(a, b, xs)
    five = defaultdict(lambda: 5)
    five["k"] += 1
    print(five["k"], five["z"], len(five))
    names = defaultdict(str)
    names[1] += "ab"
    names[1] += "c"
    print(names, names[2] == "")
    fl = defaultdict(float)
    fl["a"] += 1.5
    print(fl, fl["b"])
    m = defaultdict(dict)
    m["a"]["b"] = 3
    m["a"]["c"] = 4
    print(m)


if __name__ == "__main__":
    main()
