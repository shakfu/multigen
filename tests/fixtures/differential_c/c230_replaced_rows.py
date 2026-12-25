class Cache:
    def __init__(self) -> None:
        self.rows: dict[str, list[int]] = {}
        self.names: dict[int, list[str]] = {}
        self.grid: list[list[int]] = [[1, 2], [3, 4]]
        self.held: dict[str, list[int]] = {"a": [1, 2, 3]}

    def put(self, k: str, n: int) -> None:
        self.rows[k] = [n, n + 1, n + 2]
        self.names[n % 3] = ["n" + str(n), "a string longer than the inline buffer"]

    def bump(self, k: str) -> None:
        self.rows[k] = [self.rows[k][0] + 1, self.rows[k][-1] + 1]
        self.grid[0] = self.grid[0] + [self.grid[-1][0]]

    def evict(self, k: str) -> int:
        self.held[k] = [9]
        return 0

    def risky(self, k: str) -> int:
        n: int = self.held[k][2] + self.evict(k)
        row: list[int] = self.held[k]
        return row[0] + n


def main() -> None:
    c: Cache = Cache()
    for i in range(20):
        c.put("k" + str(i % 4), i)
        c.bump("k" + str(i % 4))
    del c.rows["k1"]
    print(c.rows["k0"], c.rows["k3"], c.names[1], c.grid, len(c.rows))
    old: list[str] = []
    for k in c.rows:
        if len(c.rows[k]) > 0:
            old.append(k)
    for k in old:
        del c.rows[k]
    print(len(c.rows))
    print(c.risky("a"))
    c.held["b"] = [5, 6, 7]
    print(c.held["b"][0])
    d: dict[str, list[int]] = {"x": [1, 2], "y": [3]}
    for i in range(5):
        d["x"] = [d["x"][0] + i, d["x"][-1]]
        d["y"] = [d["x"][0]]
    del d["y"]
    print(d["x"], len(d))
    e: dict[str, list[int]] = {"x": [1, 2]}
    r: list[int] = e["x"]
    e["x"] = [7]
    print(r[1], e["x"])
    m: list[list[int]] = [[1], [2], [3]]
    m[1] = [5, 6]
    del m[0]
    m[-1] = [len(m)]
    print(m)
    m.clear()
    m.append([4])
    print(m, len(m))
    d.clear()
    d["q"] = [1]
    print(d["q"], len(d))
    t: dict[int, list[int]] = {}
    for i in range(6):
        if i % 2 in t:
            t[i % 2].append(i)
        else:
            t[i % 2] = [i]
    s: int = 0
    for k, v in t.items():
        s += k * sum(v)
    t[0] = [s]
    print(t[0], t[1])


if __name__ == "__main__":
    main()
