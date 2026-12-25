"""C240: a name, field, row, dict value, argument and return value hold one list, and each sees the others' changes."""


class Box:
    def __init__(self, xs: list[int]) -> None:
        self.xs: list[int] = xs
        self.rows: list[list[int]] = [xs, [0]]

    def swap(self, xs: list[int]) -> list[int]:
        old: list[int] = self.xs
        self.xs = xs
        return old


def grow_both(xs: list[int], ys: list[int]) -> int:
    xs.append(100)
    ys.append(200)
    xs = [1]
    xs.append(2)
    return len(ys)


def pick(xs: list[int], ys: list[int], first: bool) -> list[int]:
    return xs if first else ys


def main() -> None:
    a: list[int] = [1, 2]
    b: list[int] = a
    box: Box = Box(a)
    d: dict[str, list[int]] = {"k": a}
    m: list[list[int]] = [a, a]
    b.append(3)
    box.xs.append(4)
    box.rows[0].append(5)
    d["k"].append(6)
    m[1][0] = 7
    print(a, b, box.xs, box.rows, d["k"], m)
    print(grow_both(a, b), a)
    old: list[int] = box.swap([9])
    old.append(8)
    print(a, box.xs)
    picked: list[int] = pick(b, box.xs, False)
    picked.sort()
    c: list[int] = pick(a, box.xs, True)
    c += [10]
    print(a, m[0], [row for row in m])
    d.setdefault("z", a)
    d["z"].append(11)
    more: dict[str, list[int]] = {"k": box.xs}
    d.update(more)
    d["k"].append(12)
    print(d["z"], box.xs)
    row: list[int] = m.pop()
    del d["z"]
    m.clear()
    a = []
    print(row, a, len(m))


if __name__ == "__main__":
    main()
