"""C206: pop, setdefault, update, clear and del on dicts with str and int keys."""


def bump(log: list[int], n: int) -> int:
    log.append(n)
    return n


def forget(d: dict[str, int], key: str) -> None:
    del d[key]
    d.setdefault("new", 3)


def str_keys() -> None:
    d: dict[str, int] = {"a": 1, "b": 2, "c": 3}
    print(d.pop("b"), d.pop("zz", -1), d)
    print(d.setdefault("a", 9), d.setdefault("k" + str(1), 4), d)
    other: dict[str, int] = {"z": 26, "a": 100}
    d.update(other)
    d.update(d)
    forget(d, "c")
    print(d, other)
    d.clear()
    print(d, len(d))
    d["again"] = 1
    print(d)


def int_keys() -> None:
    d: dict[int, float] = {5: 5.5, 1: 1.5, 9: 9.5}
    del d[5]
    d[5] = 0.5
    print(d, d.pop(9), d.pop(100, -1.0))
    counts: dict[int, int] = {}
    for i in range(300):
        counts[i % 90] = counts.setdefault(i % 90, 0) + i
    for i in range(0, 90, 3):
        del counts[i]
    print(len(counts), counts[1], counts[89], 87 in counts, 88 in counts)
    log: list[int] = []
    print(counts.pop(bump(log, 1), bump(log, 2)), counts.setdefault(bump(log, 3), bump(log, 4)), log)


def raises() -> None:
    d: dict[str, int] = {"a": 1, "b": 2}
    try:
        d.pop("x")
    except KeyError:
        print("pop")
    try:
        del d["x"]
    except KeyError:
        print("del")
    try:
        for key in d:
            del d[key]
    except RuntimeError:
        print("changed", d)


def main() -> None:
    str_keys()
    int_keys()
    raises()


if __name__ == "__main__":
    main()
