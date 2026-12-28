"""C603: random operations on nested containers."""


def main() -> None:
    v0: set[str] = {"a", "a"}
    v1: list[dict[int, float]] = [{}]
    v2: dict[str, dict[str, int]] = {}
    v3: dict[int, str] = {0: "a", 0: "b"}
    try:
        v3 = {2: "a"}
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        print(42, v2["b"], v3 == {2: "a", 0: "a"})
    except (KeyError, IndexError, ValueError):
        print("error")
    v4: dict[str, str] = {"b": "a", "a": "b"}
    try:
        v4 = {"b": "b", "b": "b"}
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        print(v1[2][1] == 0.5 and v1[2][1] == 1.0)
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        print(95, v1[0], v2["a"]["a"] == 2)
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v3.update(v3)
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v1[2].update(v1[0])
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v3[2] = v3[0]
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v3[1] = "a"
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v4 = v4
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v3[2] = "a"
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        print(58, v3, "a" not in v2)
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v4 = v4
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v4["a"] = "a"
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v0.clear()
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        print(len(v0))
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        for y7, x7 in v4.items():
            print(y7, x7)
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        print(49, v1, v3 != {})
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        del v2["a"]
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        del v2["b"]["b"]
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v4 = v4
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        print(31, v2["b"], v2["a"]["a"] == 0)
    except (KeyError, IndexError, ValueError):
        print("error")
    v7: dict[str, float] = {"a": 0.5, "b": -2.25, "a": 1.0}
    try:
        v7 = {}
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        v3[2] = v4["a"]
    except (KeyError, IndexError, ValueError):
        print("error")
    try:
        print(29, v1[2], v1 != [{2: -2.25}])
    except (KeyError, IndexError, ValueError):
        print("error")
    print(sorted(v0))
    print(v1)
    print(v2)
    print(v3)
    print(v4)
    print(v7)


if __name__ == "__main__":
    main()
