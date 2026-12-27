"""`:=` in tests, loops, `and`/`or`, comprehensions, calls and f-strings."""


class Node:
    def __init__(self, value: int, next: "Node | None") -> None:
        self.value = value
        self.next = next

    def follow(self) -> "Node | None":
        return self.next


class Reader:
    def __init__(self, lines: list[str]) -> None:
        self.lines = lines
        self.at = 0

    def read(self) -> str:
        self.at += 1
        return self.lines[self.at - 1] if self.at <= len(self.lines) else ""


def f(name: str, n: int) -> int:
    print("run", name)
    return n


def lookup(d: dict[str, int], key: str) -> str:
    if (n := d.get(key)) is not None:
        return f"{key}={n + 1}"
    return key + "?"


def described(d: dict[str, int], keys: list[str]) -> list[str]:
    return [f"{k}:{n}" for k in keys if (n := d.get(k, 0)) > 1]


def count(n: int) -> int:
    steps = 0
    while (n := n // 2) > 0:
        steps += 1
    return steps


def total(node: "Node | None") -> int:
    found = 0
    while (here := node) is not None:
        found += here.value
        node = here.follow()
    return found


def guarded(text: str) -> int:
    try:
        if (n := int(text)) > 5:
            raise ValueError(f"{n} is too large")
        return n
    except ValueError:
        return -1


def main() -> None:
    xs = [3, 1, 4, 1, 5]
    if (n := len(xs)) > 3:
        print("long", n)
    print(n)
    reader = Reader(["one", "two", "", "three"])
    while line := reader.read():
        print(line.upper(), len(line))
    print(repr(line), reader.at)
    while (text := reader.read()) != "":
        print(text + "!")
    d = {"a": 1, "b": 5}
    print(lookup(d, "a"), lookup(d, "z"), described(d, ["a", "b", "c"]))
    print(count(100), total(Node(1, Node(2, Node(3, None)))), guarded("3"), guarded("9"), guarded("x"))
    print([y for x in xs if (y := x * x) > 5], y)
    print([last := x + 1 for x in xs], last)
    if any((w := x) > 3 for x in xs):
        print("witness", w)
    if n > 9 and (m := f("not run", 1)):
        print("no")
    elif (m := f("m", 2)) == 2 or f("not run", 3):
        print("m is", m)
    print(k := 7, k + 1, (k := k + 1) * k, k)
    print(f"{(k := 3)} {k} {k + (k := 5)} {k}")
    a = b = 1
    a = (b := a + 5) + b
    print(a, b, (a := 1) + (a := 2) * a, a)
    print(1 < (c := f("c", 3)) < c + 1, c)
    names: list[str] = []
    for name in (words := "b a c".split()):
        names.append(first := name + name)
    print(names, words, first)
    if (parts := "x,y".split(",")) and len(parts) == 2:
        parts.append("z")
    print(parts, sorted(ordered := parts + words), len(ordered))
    s = "ab"
    s = s + (s := "c" + s) + s
    print(s)
    print(max((p := 4), 2), p, [q := 1, q + 1, q := 5], q)
    print((t := (1, "x"))[1], t, "yes" if (z := n - 5) else "no", z)
    (u := 5)
    print(u)
    return None


if __name__ == "__main__":
    main()
