"""C585: nested dicts of the module, as arguments, copied and swapped."""

rules: dict[str, dict[str, int]] = {"a": {"x": 1}, "b": {}}
table = {"p": {"q": 1.5}, "r": {"s": 2.5}}
COUNTS: dict[int, dict[int, int]] = {}


def bump(i: int, j: int) -> int:
    COUNTS.setdefault(i, {})
    COUNTS[i][j] = COUNTS[i].get(j, 0) + 1
    return COUNTS[i][j]


def total(d: dict[str, dict[str, int]]) -> int:
    t = 0
    for row in d.values():
        for v in row.values():
            t += v
    return t


def main() -> None:
    rules["b"]["y"] = 5
    rules["b"]["y"] *= 3
    print(rules, table, total(rules), total({"k": {"j": 4}, "e": {}}))
    print(bump(1, 2), bump(1, 2), bump(2, 2), COUNTS)
    total({})
    copy = rules
    copy["a"]["x"] = 9
    print(rules["a"]["x"], rules == copy, rules == {"a": {"x": 9}, "b": {"y": 15}})
    shallow = rules.copy()
    shallow["a"]["x"] = 0
    shallow["z"] = {}
    print(rules, shallow, shallow == rules, shallow != rules)
    rules["b"], rules["a"] = rules["a"], rules["b"]
    print(rules)
    if rules["a"] and not shallow["z"]:
        print("truth")


if __name__ == "__main__":
    main()
