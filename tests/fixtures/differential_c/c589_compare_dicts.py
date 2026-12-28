"""C589: == of dicts ignores order, compares lists inside them, and holds for one object."""


def main() -> None:
    a = {"x": 1, "y": 2}
    b = {"y": 2, "x": 1}
    print(a == b, a != b, a == {}, {} == a, a == {"x": 1}, not a == b)
    s = {1: "a", 2: "b"}
    t = {2: "b", 1: "a"}
    print(s == t, s == {1: "a", 2: "c"}, s == dict(t))
    f: dict[float, float] = {1.5: 2.0}
    print(f == {1.5: 2.0}, f == {1.5: 2.5})
    l1 = {"a": [1, 2]}
    print(l1 == {"a": [1, 2]}, l1 == {"a": [2, 1]}, l1 == {"a": []}, [[1], [3]] == [[1], [3]], [[1]] != [[2]])
    nan = float("nan")
    g = {"n": nan}
    print(g == g, g == {"n": 1.0})
    st = [["a"], ["b", "c"]]
    print(st == [["a"], ["b", "c"]], ["a"] in st, st.index(["b", "c"]))
    if a == b and l1 != {}:
        print("ok")
    x = a if a == b else b
    x["k"] = 9
    print(a == b, a)


if __name__ == "__main__":
    main()
