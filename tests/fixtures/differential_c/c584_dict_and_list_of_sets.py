"""C584: sets as the values of a dict and the elements of a list."""


def main() -> None:
    s: dict[str, set[str]] = {}
    s["a"] = {"x"}
    s["a"].add("y")
    s.setdefault("b", set()).add("q")
    s["a"] |= {"z", "x"}
    s["b"] -= {"q"}
    print({k: sorted(v) for k, v in s.items()}, len(s["b"]))
    t = s["a"]
    t.discard("x")
    print(sorted(s["a"]), "x" in s["a"], "y" in s["a"])
    print(s["a"] == {"y", "z"}, s["b"] == set(), s == {"a": {"z", "y"}, "b": set()}, s != {"a": {"z"}})
    e: dict[int, set[int]] = {k: set() for k in range(3)}
    e[1].add(4)
    e[2] = e[1] | {7}
    print(e[0] == set(), sorted(e[2]), e == {0: set(), 1: {4}, 2: {4, 7}})
    r: dict[str, set[int]] = {"one": {1}}
    print(len(r))
    lst: list[set[int]] = [{1}, set(), {2}]
    lst.append({3})
    lst[1].add(9)
    lst[0] = {5}
    print({9} in lst, lst.index({2}), lst.count({3}), {77} in lst)


if __name__ == "__main__":
    main()
