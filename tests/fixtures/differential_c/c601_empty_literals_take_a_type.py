"""C601: an empty literal that is compared, sought or added has the type of the container."""


def main() -> None:
    a: list[set[int]] = [{1}, set()]
    print(set() in a, {1} in a, {2} in a, set() not in a)
    b: list[dict[str, list[int]]] = [{}, {"a": []}]
    print({} in b, {"a": []} in b, [] == b[1]["a"], b == [], b[0] == {})
    b += [{}]
    b.extend([{"z": []}])
    b.extend([])
    b[0].update({})
    print(b, b[2] is b[0])
    f: dict[str, int] = {}
    f.update({})
    c: list[list[int]] = [[]]
    print([] in c, [1] in c, c.count([]), c.index([]))
    c.append([1])
    c.remove([])
    print(c, f)


if __name__ == "__main__":
    main()
