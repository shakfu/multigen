"""C595: sorted(), max(), enumerate() and comprehensions over the items of a dict of dicts."""


def flat(d: dict[str, dict[str, int]]) -> list[tuple[str, str, int]]:
    return [(a, b, v) for a, row in d.items() for b, v in row.items()]


def main() -> None:
    d = {"b": {"x": 1, "y": 2}, "a": {"z": 0}}
    print(flat(d), sorted(d.items()), sorted(d.items(), reverse=True), max(d.items()), list(d.items()))
    for k, row in sorted(d.items()):
        for c, n in sorted(row.items(), key=lambda kv: -kv[1]):
            print(k, c, n)
    print(sorted(d.values(), key=len), sorted(d, key=lambda k: len(d[k])))
    for i, (k, row) in enumerate(d.items()):
        print(i, k, row)
    vals = list(d.values())
    vals[0]["x"] = 11
    print(d, vals)
    print({k: {j: v + 1 for j, v in row.items() if v} for k, row in d.items()})
    print([{j for j in row if j == "x"} == {"x"} for row in d.values()], [list(row) for row in d.values()])
    big = {i: {j: i * j for j in range(3)} for i in range(3)}
    print(big, big[2][2], sum(sum(r.values()) for r in big.values()))
    big[1] = big[2]
    big[1][0] = -1
    print(big, big[1] is big[2], big[1] is not big[0])
    print(*d["b"], *vals)
    a, b = d["b"], d["a"]
    a, b = b, a
    print(a, b)
    first, *rest = vals
    print(first, rest)


if __name__ == "__main__":
    main()
