"""C586: a list of dicts is sorted, searched and sliced; a list is three levels deep."""


def main() -> None:
    m: list[list[list[int]]] = [[[1, 2], [3]], [[4]]]
    m[0][1].append(8)
    m[0][0][1] = 7
    m[1] = [[5], []]
    m.append([])
    print(m, m[0][1][1], len(m[1]), m == [[[1, 7], [3, 8]], [[5], []], []])
    recs: list[dict[str, int]] = [{"a": 1}, {}, {"b": 2, "a": 3}]
    recs[1]["a"] = 2
    print(sorted(recs, key=lambda r: r["a"], reverse=True))
    recs.sort(key=lambda r: -r["a"])
    print(recs, [r["a"] for r in recs if "b" not in r], {"a": 1} in recs)
    recs.remove({"a": 1})
    recs.insert(0, {"z": 26})
    last = recs.pop()
    print(recs, last, recs.index(last) if last in recs else -1)
    print(recs[::-1], recs[0:1], recs + [{"n": 1}])
    grid = [[{"v": i * j} for j in range(2)] for i in range(2)]
    grid[1][1]["v"] += 5
    print(grid)
    for a in m:
        for b in a:
            for c in b:
                print(c, end=" ")
    print()
    rows = [{"id": i, "sq": i * i} for i in range(4)]
    print(sum(r["sq"] for r in rows), max(rows, key=lambda r: r["sq"]))


if __name__ == "__main__":
    main()
