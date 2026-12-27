"""C289: lists and dicts whose elements may be None, and d.get(k) without a default."""


def scan(xs: list[int | None]) -> int:
    n: int = 0
    for x in xs:
        if x is None:
            continue
        n += x
    return n


def lookup(d: dict[str, int], k: str) -> int | None:
    return d.get(k)


def pick(d: dict[str, list[int]], k: str) -> list[int] | None:
    return d.get(k)


def main() -> None:
    xs: list[int | None] = [1, None, 3]
    xs.append(None)
    xs.append(7)
    print(xs, scan(xs), len(xs))
    xs[1] = 20
    xs[0] = None
    print(xs, xs[0] is None, [x for x in xs if x is not None])
    ys: list[int | None] = [x if x > 1 else None for x in range(4)]
    print(ys)
    d: dict[str, int] = {"a": 1, "z": 0}
    v = d.get("a")
    w = d.get("b")
    print(v, w, d.get("z"), d.get("q") is None, lookup(d, "a"), lookup(d, "nope"))
    if v is not None and w is None:
        print(v + 1)
    print(d.get("z") or 5, d.get("a") or 5)
    e: dict[str, int | None] = {"p": None, "q": 4}
    e["r"] = None
    e["s"] = 9
    print(e, e["q"], e.get("p"), e.get("zz"), e.get("s"))
    g: dict[str, list[int]] = {"k": [1, 2]}
    got = pick(g, "k")
    if got is not None:
        got.append(3)
    print(g, pick(g, "x") is None)
    if got:
        print("nonempty", got[0], got[1:], sum(got))
    names: dict[int, str] = {1: "one"}
    for i in range(3):
        s = names.get(i)
        print(i, s if s is not None else "?", s)
    k: int | None = None
    for i in range(5):
        if k is None:
            k = i
        else:
            k = k + i
    print(k, any(x for x in xs), all(x for x in xs))
    while k is not None:
        k = k - 3 if k > 3 else None
        print(k, end=" ")
    print()


if __name__ == "__main__":
    main()
