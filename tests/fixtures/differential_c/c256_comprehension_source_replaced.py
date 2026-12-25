"""C256: a comprehension's elements empty or replace the container it runs over."""


class Bag:
    def __init__(self) -> None:
        self.ws: list[str] = ["alpha long enough to live on the heap", "beta long enough to live on the heap"]
        self.n: dict[str, int] = {"one long enough to live on the heap": 1, "two long enough to live on the heap": 2}
        self.kids: list[Bag] = []

    def wipe(self) -> int:
        self.ws.clear()
        self.ws.append("gamma")
        return 1

    def swap(self) -> int:
        self.n = {"three": 3}
        self.kids = []
        return 2

    def size(self) -> int:
        return len(self.ws)

    def has(self, w: str) -> bool:
        return any(x == w for x in self.ws)


def main() -> int:
    b = Bag()
    print([f"{b.wipe()} {w}" for w in b.ws])
    print([f"{b.swap()} {k}" for k in b.n], [f"{k}" for k in b.n])
    b = Bag()
    print(any(f"{b.wipe()} {w}" == "1 gamma" for w in b.ws))
    b = Bag()
    print(all(f"{b.swap()} {k} {v}" != "" for k, v in b.n.items()), b.n)
    b.kids.append(Bag())
    b.kids.append(Bag())
    print([k.size() + b.swap() for k in b.kids], len(b.kids))
    print(b.has("gamma"), b.has("beta long enough to live on the heap"))
    return 0


if __name__ == "__main__":
    main()
