"""C591: fields that hold nested dicts, returned and changed through a method."""


class Store:
    def __init__(self) -> None:
        self.data: dict[str, dict[str, list[int]]] = {}
        self.index: dict[int, set[str]] = {}
        self.last: dict[str, int] = {}

    def add(self, table: str, key: str, value: int) -> None:
        if table not in self.data:
            self.data[table] = {}
        if key not in self.data[table]:
            self.data[table][key] = []
        self.data[table][key].append(value)
        self.index.setdefault(value, set()).add(table + "." + key)
        self.last = {"t": value}

    def table(self, name: str) -> dict[str, list[int]]:
        return self.data[name]

    def row(self, name: str, key: str) -> list[int]:
        return self.data[name].get(key, [])


def main() -> None:
    s = Store()
    for i in range(5):
        s.add("t" + str(i % 2), "k" + str(i % 3), i)
    s.add("t0", "k0", 0)
    print(s.data, s.table("t0")["k0"], s.row("t1", "zz"), s.table("t1").keys())
    print(sorted(s.index[0]), s.last == {"t": 0}, s.table("t0") == s.data["t0"])
    s.table("t0")["new"] = [1, 2]
    s.table("t0")["new"][0] += 5
    s.data["t1"]["k1"][-1] = 100
    print(s.data)
    for name in sorted(s.data):
        for key, vals in sorted(s.data[name].items()):
            print(name, key, sum(vals))


if __name__ == "__main__":
    main()
