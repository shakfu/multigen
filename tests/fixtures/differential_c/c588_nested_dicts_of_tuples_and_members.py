"""C588: tuples and Enum members as keys and values of nested dicts."""

from enum import Enum


class Color(Enum):
    RED = 1
    BLUE = 2


def main() -> None:
    d: dict[str, dict[str, tuple[int, str]]] = {"a": {"t": (1, "x")}}
    d["a"]["u"] = (2, "y")
    n, s = d["a"]["u"]
    print(d, n, s, d["a"]["t"][1])
    e: dict[Color, dict[Color, int]] = {Color.RED: {Color.BLUE: 1}}
    e[Color.BLUE] = {}
    e[Color.BLUE][Color.RED] = 7
    print(e, e[Color.BLUE][Color.RED])
    g: dict[tuple[int, int], dict[str, float]] = {}
    g[(1, 2)] = {"w": 1.0}
    g.setdefault((3, 4), {})["w"] = 2.5
    print(g, g[1, 2]["w"], g == {(1, 2): {"w": 1.0}, (3, 4): {"w": 2.5}})
    o: dict[str, dict[str, int]] = {"a": {"b": 1}}
    v = o.get("a")
    if v is not None:
        v["c"] = 3
    w = o.get("zz")
    print(o, v, w is None)
    o2: dict[str, dict[str, bool]] = {"a": {"b": True}}
    print(o2, o2["a"]["b"] and o2["a"]["b"])
    if (r := o2["a"]) and r["b"]:
        print("walrus", r)


if __name__ == "__main__":
    main()
