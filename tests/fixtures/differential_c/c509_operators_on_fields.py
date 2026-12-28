"""C509: augmented assignment of instances in fields, dicts and lists, and operators in try/finally."""


class V:
    def __init__(self, x: int) -> None:
        self.x = x

    def __add__(self, o: "V") -> "V":
        return V(self.x + o.x)

    def __radd__(self, n: int) -> "V":
        return V(self.x + n)

    def __eq__(self, o: object) -> bool:
        if isinstance(o, V):
            return self.x == o.x
        return False

    def __repr__(self) -> str:
        return f"V{self.x}"


class Acc:
    def __init__(self) -> None:
        self.t = V(0)
        self.by: dict[str, V] = {}
        self.all: list[V] = [V(0), V(0)]

    def feed(self, k: str, v: V) -> None:
        self.t += v
        self.by[k] = self.by.get(k, V(0)) + v
        self.by[k] += v
        self.all[-1] += v
        self.all[len(self.by) % 2] += self.all[0] + v


def risky(xs: list[V], i: int) -> V:
    t = V(0)
    try:
        for k in range(i):
            t += xs[k]
    except IndexError:
        t += V(100)
        return t
    finally:
        t += V(1000)
        xs.append(t)
    return t + V(5)


def main() -> None:
    a = Acc()
    for i, k in enumerate("abcab"):
        a.feed(k, V(i))
    print(a.t, a.by, a.all, 5 + V(1))
    xs = [V(1), V(2)]
    print(risky(xs, 2), risky(xs, 9), xs)
    f = [v + v for v in xs if v != V(2)]
    print(f, xs.index(V(2)), xs.count(V(1)), V(2) in xs)
    xs.remove(V(2))
    print(xs, [V(1)] == [V(1)], [V(1)] != [V(2)], (V(1), 2) == (V(1), 2))
    s = "none" if V(1) == V(2) else "same" if V(1) == V(1) else "?"
    print(s)
    match V(1).x:
        case 1:
            print("one", V(1) + V(1) + V(1))


if __name__ == "__main__":
    main()
