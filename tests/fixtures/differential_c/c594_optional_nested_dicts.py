"""C594: a nested dict that may be None, and None as the value of one."""

from typing import Optional


def find(d: dict[str, dict[str, int]], k: str) -> Optional[dict[str, int]]:
    if k in d:
        return d[k]
    return None


def merge(a: dict[str, int], b: dict[str, int]) -> dict[str, int]:
    out = dict(a)
    out.update(b)
    return out


def main() -> None:
    d = {"a": {"x": 1}}
    r = find(d, "a")
    if r is not None:
        r["y"] = 2
        print(r["y"])
    print(find(d, "b") is None, d)
    print(merge(d["a"], {"z": 3}), merge({}, d["a"]) == d["a"])
    m: dict[str, dict[str, Optional[int]]] = {"a": {"x": None, "y": 1}}
    m["a"]["z"] = None
    print(m, m["a"]["x"] is None)
    pairs: list[tuple[str, dict[str, int]]] = [("a", {"q": 1}), ("b", {})]
    for name, val in pairs:
        val["n"] = len(name)
        print(name, val)
    print(pairs)
    t = (d, 5)
    t[0]["a"]["x"] = 50
    print(d, t)


if __name__ == "__main__":
    main()
