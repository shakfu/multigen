"""C288: int, float, bool, str and lists that may be None: locals, parameters, fields, results and error texts."""

from dataclasses import dataclass


def find(xs: list[int], x: int) -> int | None:
    for i in range(len(xs)):
        if xs[i] == x:
            return i
    return None


def best(xs: list[float]) -> float | None:
    top: float | None = None
    for x in xs:
        if top is None or x > top:
            top = x
    return top


def name(n: int) -> str | None:
    if n > 1:
        return "nn"
    if n == 1:
        return ""


def flag(n: int) -> bool | None:
    return None if n == 0 else n > 5


def total(xs: list[int] | None = None, start: int | None = None) -> int:
    if xs is None:
        xs = [1, 2, 3]
    result: int = start or 0
    for x in xs:
        result += x
    return result


class Config:
    def __init__(self, limit: int | None = None, title: str | None = None) -> None:
        self.limit = limit
        self.title: str | None = title
        self.size = limit if limit is not None else 10

    def describe(self) -> str:
        if self.title is not None and self.limit is not None:
            return f"{self.title}:{self.limit}"
        return f"{self.title}/{self.limit}"


@dataclass
class Row:
    key: str
    value: float | None = None
    tags: list[str] | None = None


def main() -> None:
    i = find([1, 2, 3], 3)
    print(i, find([1], 9), i == 2, i != 2, find([1], 9) == 0)
    if i:
        print("found", i + 1)
    j = find([5], 5)
    if j:
        print("wrong")
    if not j:
        print("zero is false", j)
    if j is not None:
        print(j + 1, -j, j < 5)
    print(best([]), best([1.5, 2.5, 0.5]))
    for k in range(3):
        s = name(k)
        print(s, s is None, s == "nn", s == "", bool(s), f"<{s}>", str(s))
        if s:
            print(s.upper(), len(s), s + "!")
    print(flag(0), flag(3), flag(7), flag(0) == flag(3), flag(0) == flag(0))
    print(total(), total([5]), total(start=4), total([], 0))
    c: Config = Config()
    d: Config = Config(5, "five")
    print(c.describe(), d.describe(), c.size, d.size, c.limit is None)
    d.limit = None
    d.title = "other"
    print(d.describe())
    d.limit = 3
    d.limit += 4
    print(d.limit)
    rows: list[Row] = [Row("a"), Row("b", 2.0), Row("c", tags=["x"])]
    for r in rows:
        v = r.value
        print(r.key, r.value, v is None, r.tags is None, v or 1.5)
        t = r.tags
        if t is not None:
            t.append("y")
            print(t, len(t), r.tags == None)
    n: int | None = None
    try:
        print(n + 1)
    except TypeError as e:
        print("TypeError", e)
    n = 5
    n += 1
    print(n, n * 2)
    try:
        q: int | None = find([], 1)
        print(3 < q)
    except TypeError as e:
        print("TypeError", e)
    u: str | None = name(0)
    try:
        print(u.upper())
    except Exception as e:
        print("caught", e)
    try:
        print(len(u))
    except TypeError as e:
        print("TypeError", e)


if __name__ == "__main__":
    main()
