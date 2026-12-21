"""C170: dataclass and nested list fields, fields passed to a mutating function, comprehensions over fields."""

from dataclasses import dataclass


@dataclass
class Rec:
    name: str
    xs: list[int]
    d: dict[str, int]


class Grid:
    def __init__(self, n: int) -> None:
        self.rows: list[list[int]] = []
        for i in range(n):
            self.rows.append([i * j for j in range(n)])
        self.words: list[str] = ["a", "b"]
        self.scores: dict[int, int] = {1: 10, 2: 20}

    def bump(self) -> None:
        self.rows[1][1] = 99
        self.words.append("c")
        self.scores[3] = 30


def fill(xs: list[int], n: int) -> None:
    for i in range(n):
        xs.append(i)


def main() -> int:
    xs0: list[int] = [1, 2]
    d0: dict[str, int] = {"a": 1}
    r = Rec("r", xs0[:], d0)
    r.xs.append(3)
    r.d["b"] = 2
    print(r.name, r.xs, r.d, len(r.xs))
    g = Grid(3)
    g.bump()
    print(g.rows, g.words, g.scores)
    for k, v in g.scores.items():
        print(k, v)
    for w in g.words:
        print(w)
    print(sum(r.xs), max(r.xs), sorted(r.xs), r.xs[1:])
    fill(r.xs, 2)
    print(r.xs)
    total = 0
    for row in g.rows:
        for v in row:
            total += v
    print(total, f"{r.xs}", str(g.words))
    g.words = ["z"]
    g.scores = {}
    r.xs = [x * 2 for x in r.xs]
    print(g.words, g.scores, r.xs)
    return 0


if __name__ == "__main__":
    main()
