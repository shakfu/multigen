"""C248: a loop over a dict or set that another name changes raises, or goes on with the old text."""


def grow(s: set[int], t: set[int]) -> int:
    n = 0
    for x in s:
        t.add(x + 50)
        n += 1
    return n


def words(s: set[str], t: set[str]) -> int:
    n: int = 0
    for w in s:
        t.add(w)
        n += 1
    return n


def main() -> None:
    a: set[int] = {1, 2, 3}
    b: set[int] = set()
    print(grow(a, b), len(b))
    w: set[str] = {"a long enough text to be on the heap of the program", "b"}
    print(words(w, w), len(w))
    try:
        print(grow(a, a))
    except RuntimeError as e:
        print(e)
    d: dict[str, int] = {"some key that is long enough for the heap": 1, "k2": 2}
    e2 = d
    try:
        for k in d:
            e2[k + "!"] = 1
            print(k)
    except RuntimeError as e:
        print(e)
    f: dict[int, str] = {1: "one is a long text, longer than any inline buffer", 2: "two"}
    g = f
    for i, text in f.items():
        g[i] = "replaced " + str(i)
        print(text, g[i])
    for text in g.values():
        f[2] = "again and again and again and again"
        print(text)
    h: dict[str, str] = {"k": "value that is long enough to be on the heap, really"}
    m = h
    v = h["k"]
    m["k"] = "x"
    print(v, m)
    v = m.pop("k")
    print(v, h, len(h))


if __name__ == "__main__":
    main()
