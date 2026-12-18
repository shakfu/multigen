"""C84: dict and set operations, iteration over keys, values and items, counting."""


def main() -> int:
    d: dict[str, int] = {"a": 1, "b": 2}
    d["c"] = 3
    d["a"] = 10
    print(len(d), d["a"], "b" in d, "z" in d, 0)
    for k in d:
        print(k, d[k])
    for k, v in d.items():
        print(k, v)
    total: int = 0
    for v in d.values():
        total += v
    print(total)
    for k in d.keys():
        print(k)
    print(len(d))
    m: dict[int, int] = {}
    for i in range(5):
        m[i * i] = i
    print(m[16], len(m), 9 in m)
    counts: dict[str, int] = {}
    word_list: list[str] = "a b a c b a".split()
    for w in word_list:
        if w in counts:
            counts[w] = counts[w] + 1
        else:
            counts[w] = 1
    for w, c in counts.items():
        print(w, c)
    fd: dict[str, float] = {"x": 1.5}
    fd["y"] = 2.5
    print(fd["x"] + fd["y"], len(fd))
    s: set[int] = set()
    s.add(3)
    s.add(3)
    s.add(5)
    print(len(s), 3 in s, 4 in s)
    s.discard(3)
    s.remove(5)
    print(len(s))
    names: set[str] = set()
    names.add("x")
    print("x" in names, len(names))
    return 0


if __name__ == "__main__":
    main()
