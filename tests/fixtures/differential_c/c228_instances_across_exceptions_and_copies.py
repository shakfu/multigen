from dataclasses import dataclass


@dataclass
class Pt:
    x: int
    name: str


class Pair:
    def __init__(self, a: Pt, b: Pt) -> None:
        self.a: Pt = a
        self.b: Pt = b


class Box:
    def __init__(self, p: Pt, n: int) -> None:
        self.p: Pt = p
        self.items: list[Pt] = [p]
        if n < 0:
            raise ValueError("neg" + str(n))
        self.n: int = n

    def check(self, k: int) -> Pt:
        made: Pt = Pt(k, "made" + str(k))
        self.items.append(made)
        if k > self.n:
            raise KeyError(made.name)
        return made


def attempt(p: Pt, n: int, k: int) -> int:
    got: Pt = Pt(0, "none")
    try:
        b: Box = Box(p, n)
        got = Pt(1, "one" + str(n))
        got = b.check(k)
        p = got
    except ValueError as e:
        print("value", e, got.name)
    except KeyError as e:
        print("key", e, got.name)
    return got.x + p.x


def first(ps: list[Pt], x: int) -> Pt:
    for p in ps:
        if p.x == x:
            return p
    raise ValueError("no " + str(x))


def build(n: int) -> list[Pt]:
    return [Pt(i, "p" + str(i)) for i in range(n)]


def main() -> None:
    p: Pt = Pt(10, "ten")
    print(attempt(p, 5, 3), attempt(p, -1, 3), attempt(p, 2, 3))
    ps: list[Pt] = build(5)
    print(first(ps, 3).name, first(build(4), 2).name)
    try:
        print(first(ps, 9).name)
    except ValueError as e:
        print(e)
    evens: list[Pt] = [q for q in ps if q.x % 2 == 0]
    both: list[Pt] = evens + ps[1:3]
    evens.extend(both)
    evens += both
    ps.clear()
    both.reverse()
    both.insert(1, Pt(99, "ins"))
    both.insert(0, both[2])
    print([q.x for q in both], sum(q.x for q in evens), len(evens))
    pr: Pair = Pair(both[0], Pt(1, "b"))
    both.clear()
    print(pr.a.name, pr.b.name, pr.a == Pt(1, "b"))
    pr.a = pr.b
    pr.b = Pt(2, "c")
    print(pr.a.name, pr.b.name)
    d: dict[str, Pt] = {"k": pr.a, "l": Pt(3, "d")}
    more: dict[str, Pt] = {"k": Pt(4, "e")}
    d.update(more)
    m: dict[int, Pt] = {}
    for i in range(4):
        m[i] = Pt(i * i, "sq" + str(i))
    print(d["k"].name, m[3].name, len(d))
    print(len(list_values(m)))
    keep: list[Pt] = [v for k, v in m.items()]
    del m[1]
    m[2] = m[3]
    print([q.name for q in keep])
    last: Pt = keep[0]
    for last in keep:
        if last.x > 3:
            break
    keep.clear()
    print(last.name)


def list_values(m: dict[int, Pt]) -> list[Pt]:
    out: list[Pt] = []
    for v in m.values():
        out.append(v)
    return out


if __name__ == "__main__":
    main()
