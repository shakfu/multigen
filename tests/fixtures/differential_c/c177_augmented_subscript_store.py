"""C177: op= on list, dict, nested and field elements; the old value is read before the right side."""


class Tally:
    def __init__(self) -> None:
        self.counts: dict[str, int] = {}
        self.totals: list[float] = [0.0, 0.0]

    def see(self, word: str) -> None:
        if word not in self.counts:
            self.counts[word] = 0
        self.counts[word] += 1
        self.totals[len(word) % 2] += 0.5


def bump(xs: list[int], i: int) -> None:
    xs[i] *= 3


def main() -> None:
    xs: list[int] = [1, 2, 3]
    xs[0] += 10
    last: int = -1
    xs[last] -= 1
    i: int = 1
    xs[i] **= 2
    xs[i + 1] //= 2
    xs[0] %= 7
    bump(xs, 2)
    print(xs)
    d: dict[int, int] = {1: 5}
    d[1] += 2
    d[1] <<= 1
    print(d)
    s: dict[str, int] = {"a": 1}
    s["a"] += 41
    print(s)
    f: dict[str, float] = {"x": 1.5}
    f["x"] *= 2
    print(f)
    names: list[str] = ["ab", "cd"]
    names[1] += "!"
    print(names)
    m: list[list[int]] = [[1, 2], [3, 4]]
    m[1][0] += 100
    print(m)
    t: Tally = Tally()
    ws: list[str] = ["a", "bb", "a", "ccc"]
    for w in ws:
        t.see(w)
    print(t.counts, t.totals)
    ys: list[float] = [1.0]
    ys[0] += 2
    print(ys)
    try:
        d[9] += 1
    except KeyError:
        print("missing key")
    try:
        xs[5] += 1
    except IndexError:
        print("bad index")


if __name__ == "__main__":
    main()
