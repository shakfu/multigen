"""C520: a generated program over operators, keys and dataclasses."""

from dataclasses import dataclass, field
from functools import total_ordering


@dataclass(frozen=True)
class K:
    a: int
    b: str


@total_ordering
class V:
    def __init__(self, n: int, tag: str = "") -> None:
        self.n = n
        self.tag = tag
        self.links: dict[V, int] = {}

    def __eq__(self, o: object) -> bool:
        if not isinstance(o, V):
            return NotImplemented
        return self.n == o.n

    def __hash__(self) -> int:
        return hash(self.n)

    def __lt__(self, o: "V") -> bool:
        return self.n < o.n

    def __add__(self, o: "V") -> "V":
        return V(self.n + o.n, self.tag + o.tag)

    def __sub__(self, o: "V") -> "V":
        if self.n < o.n:
            raise ValueError(f"{self} < {o}")
        return V(self.n - o.n, self.tag)

    def __mul__(self, k: int) -> "V":
        return V(self.n * k, self.tag)

    def __rmul__(self, k: int) -> "V":
        return self * k

    def __iadd__(self, o: "V") -> "V":
        self.tag += o.tag
        return self

    def __neg__(self) -> "V":
        return V(-self.n, self.tag)

    def __len__(self) -> int:
        return abs(self.n)

    def __bool__(self) -> bool:
        return self.n % 3 != 0

    def __getitem__(self, i: int) -> str:
        return self.tag[i]

    def __setitem__(self, i: int, s: str) -> None:
        self.tag = self.tag[:i] + s + self.tag[i + 1 :]

    def __contains__(self, s: str) -> bool:
        return s in self.tag

    def __repr__(self) -> str:
        return f"V({self.n}, {self.tag!r})"


@dataclass
class Box:
    v: V
    ks: list[K] = field(default_factory=list)
    n: int = field(default=0, compare=False)


def pick(vs: list[V], d: V) -> V:
    for v in vs:
        if v > d:
            return v
    return d


def run(vs: list[V], b: Box) -> V:
    x = V(3, "abc")
    y = V(1, "q")
    z = b.v
    k = K(1, "p")
    ks: list[K] = [k, K(2, "q")]
    kd: dict[K, int] = {k: 1, K(0, "q"): 2}
    vd: dict[V, V] = {x: y}
    seen: set[V] = {y}
    del kd[K(2, "q")]
    print(len(kd))
    print(y, vd[V(5, "")].n)
    x = pick(vs, y) - (V(3, "bc") * -2)
    print(vs[0], len(seen))
    x[0] = "Z"
    print(x, x[0])
    x.links[y] = 1
    print(len(x.links))
    z = y
    for w in list(vs):
        print(w, z in vd)
        seen.add(V(3, "xyz"))
    print(x, sum(v.n for v in vs))
    vs.sort()
    print(vs)
    seen.discard(vs[0])
    print(sorted(seen))
    vd[max(x, z)] = y
    print(b, kd)
    kd[k] += 2
    return x + y


def main() -> None:
    for i in range(3):
        vs = [V(i, "m"), V(5 - i, "nn")]
        b = Box(V(i * 2, "bx"), [K(i, "p")])
        try:
            print(run(vs, b), vs, b)
        except (ValueError, KeyError, IndexError):
            print("stopped", vs, b)


if __name__ == "__main__":
    main()
