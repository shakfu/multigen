"""C24: dicts iterate in insertion order, and d[k] = v replaces an existing value.

STC's hmap iterated in hash order; its insert kept the old value of an existing key.
`for k in d` read the map's memory as a list.
"""


def int_keys() -> None:
    d: dict[int, int] = {}
    ks: list[int] = [50, 3, 17, 1000, 2]
    for k in ks:
        d[k] = k * 2
    d[3] = 7
    for k in d:
        print(k)
    for v in d.values():
        print(v)
    for key, value in d.items():
        print(key, value)


def literal_and_comprehension() -> None:
    d: dict[int, float] = {9: 1.5, 1: 2.5, 5: 3.5, 1: 4.5}
    for k, v in d.items():
        print(k, v)
    e: dict[int, int] = {x * 7 % 11: x for x in range(10)}
    f: dict[int, int] = {k: v + 1 for k, v in e.items() if v % 2 == 0}
    for key in f.keys():
        print(key, f[key])


def str_keys() -> None:
    d: dict[str, int] = {}
    ws: list[str] = ["pear", "apple", "fig", "apple", "kiwi"]
    for w in ws:
        if w in d:
            d[w] = d[w] + 1
        else:
            d[w] = 1
    for k in d:
        print(k)
    for k, v in d.items():
        print(k, v)
    for v in d.values():
        print(v)


def main() -> int:
    int_keys()
    literal_and_comprehension()
    str_keys()
    return 0


if __name__ == "__main__":
    main()
