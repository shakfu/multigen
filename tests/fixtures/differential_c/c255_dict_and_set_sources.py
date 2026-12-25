"""C255: comprehensions over dicts that change, and any() and all() over a set."""


def main() -> int:
    d: dict[int, str] = {3: "c", 1: "a"}
    names: dict[str, list[str]] = {"x": ["p", "q"], "y": []}
    s: set[int] = {4, 0, 9}
    print([v + "!" for v in d.values()], [k * 2 for k in d], {v: k for k, v in d.items()}, {k: d[k] for k in d})
    print([len(v) for v in names.values()], [k for k, v in names.items() if not v])
    print([", ".join(v) for v in names.values()])
    print(any(x == 9 for x in s), all(x >= 0 for x in s), len({x % 2 for x in s}))
    try:
        print([d.setdefault(k + 1, "z") for k in d])
    except RuntimeError as e:
        print("changed", e)
    d.clear()
    print([k for k in d], any(d), all(d), any(k for k in d.values()))
    return 0


if __name__ == "__main__":
    main()
