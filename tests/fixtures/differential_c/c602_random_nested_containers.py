"""C602: random operations on nested containers."""


def main() -> None:
    v0: set[str] = {"a", "b", "b"}
    v1: list[list[bool]] = [[], [True, False], [False, True]]
    v2: dict[int, dict[str, float]] = {}
    try:
        v1[0].append(True)
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v1.extend([])
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        print(list(v2))
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v0.add("b")
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v2.setdefault(0, {"b": 0.5})["b"] = -2.25
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        for y4, x4 in v2.items():
            print(y4, x4)
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        print(list(v2[2]))
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        print(v2[2].get("b", -2.25))
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        del v2[1]
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        print(sorted([len(z) for z in v1]))
    except (KeyError, IndexError, ValueError):
        print("error")
    v4: dict[str, float] = {}
    try:
        v4 = {}
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        for y6, x6 in v2[2].items():
            print(y6, x6)
    except (KeyError, IndexError, ValueError):
        print("error")
    v6: list[dict[str, bool]] = [{"b": False, "b": True}]
    try:
        v6 = [] if "b" in v2[1] else [{"a": False, "a": False, "a": True}, {"b": False, "b": True}]
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v0 -= set()
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v1[0] += [True, False, False]
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v0 -= {"a", "a"}
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        for x8 in v1[2]:
            print(x8)
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v1.append([True])
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v2[1].update(v4)
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v6 = [{"a": False, "b": True}, {}]
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v1 = []
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        del v4["b"]
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        print(46, v1, v2[2] != {"a": 0.5, "b": -2.25})
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        print("b" in v6[2], len(v6[2]))
    except (KeyError, IndexError, ValueError):
        print("error")
    print(sorted(v0))
    print(v1)
    print(v2)
    print(v4)
    print(v6)


if __name__ == "__main__":
    main()
