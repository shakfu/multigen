"""C217: a dict owns the str values it holds: stores, pop and setdefault copy them."""


def list_vals(d: dict[str, str]) -> int:
    n: int = 0
    for v in d.values():
        n += len(v)
    d["zz"] = "zz"
    return n


def part1() -> int:
    d: dict[str, str] = {"a": "x", "b": "y"}
    d["a"] = d["a"] + "!"
    d["a"] = d["a"]
    d["c"] = f"{len(d)}"
    print(d, d["a"], len(d), "a" in d, d.get("q", "none"), d.get("a", "none"))
    for k, v in d.items():
        d[k] = v + v
        print(k, v, d[k])
    x: str = d.pop("a")
    print(x, d.pop("nope", "dflt"), d)
    print(d.setdefault("new", "val" + x), d.setdefault("b", "zz"), d)
    d["b"] += "tail"
    d["b"] += "tail"
    print(d["b"].upper(), list_vals(d), d["b"] == "yytailtail")
    del d["b"]
    print(",".join(d.values()))
    e: dict[int, str] = {1: "one"}
    e[2] = "two" + x
    e[1] = e[1] + e[2]
    print(e, e[1], e.get(5, "?"))
    f = {k: v for k, v in e.items()}
    f.update(e)
    e.clear()
    print(e, f, f"{f[1]}")
    h = {str(i): str(i * i) for i in range(4)}
    print(h)
    for v in h.values():
        print(v)
    return 0


def show(s: str, d: dict[str, str]) -> None:
    d["a"] = "other"
    print(s, d)


def part2() -> int:
    d: dict[str, str] = {"a": "x"}
    s: str = d["a"]
    d["a"] = "longer text"
    show(d["a"], d)
    print(s, d.get("a", ""), d.pop("a"), d)
    print(d["a"])
    return 0


def main() -> int:
    part1()
    part2()
    return 0


if __name__ == "__main__":
    main()
