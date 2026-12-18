"""C25: adding a key while iterating a dict raises RuntimeError, as in CPython.

Unchecked, the loop read entries freed when the map grew.
"""


def int_keys() -> None:
    d: dict[int, int] = {1: 1, 2: 2}
    try:
        for k in d:
            d[k + 10] = k
    except RuntimeError:
        print("int keys raised")
    for k in d:
        d[k] = d[k] * 3
    for k, v in d.items():
        print(k, v)


def str_keys() -> None:
    d: dict[str, int] = {}
    d["a"] = 1
    try:
        for k in d.keys():
            d["b"] = 2
    except RuntimeError:
        print("str keys raised")
    print(len(d))


def main() -> int:
    int_keys()
    str_keys()
    return 0


if __name__ == "__main__":
    main()
