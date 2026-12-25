"""C252: any() and all() stop early over a generator expression, not over a list comprehension."""


def loud(x: int) -> bool:
    print("loud", x)
    return x > 1


def main() -> int:
    xs: list[int] = [1, 2, 3]
    ws: list[str] = ["a", ""]
    d: dict[str, int] = {"k": 0, "": 2}
    fs: list[bool] = [True, False]
    ss: set[int] = {0, 5}
    print(any(loud(x) for x in xs), all(loud(x) for x in xs))
    print(any([loud(x) for x in xs]), all([loud(x) for x in xs]))
    print(any(xs), all(xs), any(ws), all(ws), any(fs), all(fs), any(d), all(d), any(ss), all(ss))
    print(any(v > 1 for k, v in d.items()), all(v for v in d.values()), any(k == "k" for k in d))
    e: list[int] = []
    print(any(e), all(e), any(x for x in e), all(x for x in e))
    ok: bool = all(x > 0 for x in range(1, 5) if x != 3)
    if ok and not any(x > 3 for x in ss if x != 5):
        print("fine", ok)
    print(any(w.upper() + "x" == "Ax" for w in "b a c".split()))
    rows: list[list[int]] = [[1], [], [2]]
    print(all(rows), any(len(r) > 1 for r in rows), any(x == 2 for x in rows[2]))
    return 0


if __name__ == "__main__":
    main()
