"""C497: __getitem__, __setitem__, __call__, __matmul__ and __rmul__."""


class Vec:
    def __init__(self, xs: list[float]) -> None:
        self.xs = xs

    def __len__(self) -> int:
        return len(self.xs)

    def __getitem__(self, i: int) -> float:
        return self.xs[i]

    def __setitem__(self, i: int, v: float) -> None:
        self.xs[i] = v

    def __mul__(self, k: float) -> "Vec":
        return Vec([x * k for x in self.xs])

    def __rmul__(self, k: float) -> "Vec":
        return self * k

    def __matmul__(self, o: "Vec") -> float:
        return sum(a * b for a, b in zip(self.xs, o.xs))

    def __call__(self, i: int, d: float = 0.5) -> float:
        return self.xs[i] + d

    def __repr__(self) -> str:
        return f"Vec({self.xs})"


class Mat:
    def __init__(self, rows: list[Vec]) -> None:
        self.rows = rows

    def __getitem__(self, i: int) -> Vec:
        return self.rows[i]

    def __matmul__(self, v: Vec) -> Vec:
        return Vec([r @ v for r in self.rows])


def main() -> None:
    v = Vec([1.0, 2.0, 3.0])
    m = Mat([Vec([1.0, 0.0, 0.0]), Vec([0.0, 2.0, 0.0]), v * 2.0])
    print(m @ v, 2.0 * v, v * 0.5)
    m[1][2] = 7.0
    m[1][2] += 1.5
    m[0][0] -= 0.5
    v[0] = v[1] = 4.0
    print(m[1], m[0][0], (m @ v)[2], v(1), v(1, d=2.0), v[-1])
    for i in range(len(m[2])):
        v[i] *= m[2][i]
    print(v, len(v), v @ v)
    total = 0.0
    for r in m.rows:
        total += r[0] + (r * 2.0)[1]
    print(total, [len(r) for r in m.rows], {i: r[i] for i, r in enumerate(m.rows)})
    try:
        print(v[10])
    except IndexError as e:
        print(e)


if __name__ == "__main__":
    main()
