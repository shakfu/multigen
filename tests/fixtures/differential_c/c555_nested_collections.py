from collections import Counter, defaultdict, deque


def main() -> None:
    grid: defaultdict[int, defaultdict[int, list[str]]] = defaultdict(lambda: defaultdict(list))
    grid[1][2].append("x")
    grid[1][3].append("y")
    grid[4][2].append("z")
    print(sum(len(c) for r in grid.values() for c in r.values()))
    for r, row in sorted(grid.items(), key=lambda kv: -kv[0]):
        print(r, sorted(row))
    byq = defaultdict(deque)
    byq["a"].append(1)
    byq["a"].appendleft(0)
    print(byq["a"].popleft(), byq)
    cs = defaultdict(Counter)
    for w in ["ab", "ac", "bb"]:
        cs[w[0]][w[1]] += 1
        cs[w[0]].update(w)
    print(cs, cs["a"].most_common(1))


main()
