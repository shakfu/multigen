"""C521: a generated program over operators, keys and dataclasses."""

from dataclasses import dataclass, field
from functools import total_ordering


@dataclass(unsafe_hash=True)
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
        return V(self.n + o.n, "i")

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
    z += z if z in vd else z
    y += V(6, "xyz")
    for w in sorted(vs):
        print(w, bool(V(5, "bc")))
        del kd[b.ks[0]]
        print(len(kd))
    seen.discard(vs[-1])
    print(sorted(seen))
    vd[(y - y)] = V(6, "bc") - V(6, "")
    vd[(-vs[-1])] = vs[0]
    print(b, kd)
    y = vs[-1] - vd.get(x, y)
    print(max(max(V(5, "a"), z), (-y)), kd[K(len(vs[0]) % 3, "p")])
    ks.append(b.ks[0])
    print(ks, len(set(ks)), Box(x, ks) == Box(vs[0], ks))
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
