from collections import Counter, defaultdict, deque


def main() -> None:
    d = defaultdict(list)
    d["a"].append(1)
    for k in list(d):
        d[k + "b"].append(2)
    print(d)
    for k, v in d.items():
        v.append(9)
    print(d)
    xs = d["new"]
    xs.append(5)
    print(d["new"], len(d))
    e = d
    e["z"] = [1]
    print("z" in d)


main()
