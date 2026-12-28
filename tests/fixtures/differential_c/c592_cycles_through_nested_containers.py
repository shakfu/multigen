"""C592: reference cycles through a dict of dicts of lists, and a list of dicts."""


class Node:
    def __init__(self, n: int) -> None:
        self.n: int = n
        self.kids: dict[str, dict[int, list["Node"]]] = {}
        self.rows: list[dict[str, "Node"]] = []


def main() -> None:
    t = 0
    for i in range(200):
        a = Node(i)
        b = Node(i + 1)
        a.kids.setdefault("x", {}).setdefault(1, []).append(b)
        b.kids["y"] = {2: [a, b]}
        b.rows.append({"self": b, "a": a})
        a.rows = [{"b": b}, {}]
        t += b.kids["y"][2][0].kids["x"][1][0].n + b.rows[0]["a"].rows[0]["b"].n
    print(t)


if __name__ == "__main__":
    main()
