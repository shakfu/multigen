class Rng:
    def __init__(self, s: int) -> None:
        self.s: int = s

    def next(self, n: int) -> int:
        self.s = (self.s * 1103515245 + 12345) % 2147483648
        return (self.s // 65536) % n


class Item:
    def __init__(self, n: int) -> None:
        self.n: int = n


def main() -> None:
    r: Rng = Rng(7)
    xs: list[int] = [1, 2, 3]
    ss: list[str] = ["a", "b"]
    rows: list[list[int]] = [[1]]
    its: list[Item] = [Item(0)]
    failed: int = 0
    for turn in range(2000):
        i: int = r.next(16) - 8
        j: int = r.next(16) - 8
        k: int = r.next(7) - 3
        new: list[int] = [r.next(100) for q in range(r.next(4))]
        kind: int = r.next(8)
        try:
            if kind == 0:
                xs[i:j] = new
            elif kind == 1:
                xs[i:j:k] = new
            elif kind == 2:
                xs[i:] = xs[:j]
            elif kind == 3:
                xs[::k] = xs[::k]
            elif kind == 4:
                ss[i:j] = [str(n) * 9 for n in new]
                ss[:i] = ss[j:]
            elif kind == 5:
                ss[i:j:k] = ss[: len(new)]
            elif kind == 6:
                rows[i:j] = [new, [i], new]
                rows[i:j:k] = rows[: len(new)]
            else:
                its[i:j] = [Item(n) for n in new]
                its[j:] = its[i::2]
        except ValueError as e:
            failed += 1
            if failed % 50 == 0:
                print(e)
        if len(xs) > 30:
            xs[5:] = []
        if len(ss) > 30:
            ss[:-5] = []
        if len(rows) > 30:
            rows[2:] = rows[:2]
        if len(its) > 30:
            its[::2] = its[1::2] if len(its) % 2 == 0 else [Item(1)] * len(its[::2])
            its[:20] = []
        if turn % 40 == 0:
            print(turn, xs, ss, rows, [t.n for t in its])
    print(failed)


if __name__ == "__main__":
    main()
