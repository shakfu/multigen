"""C102: methods and constructors mutate container arguments; +=, aliasing, recursion, forwarding."""


class Acc:
    def __init__(self, start: list[int]) -> None:
        start.append(99)
        self.n = len(start)

    def fill(self, data: list[int], k: int) -> None:
        data.append(k)
        print("data", len(data))
        if k > 5:
            raise ValueError("too big")
        data.append(k + self.n)

    def merge(self, a: list[int], b: list[int]) -> int:
        a += b
        return len(a)

    def tally(self, d: dict[str, int], s: set[int], words: list[str]) -> None:
        d["x"] = len(words)
        s.add(7)
        words.append("added")
        self.relay(words)

    def relay(self, words: list[str]) -> None:
        extend_words(words, 2)


def extend_words(ws: list[str], n: int) -> None:
    for i in range(n):
        ws.append(f"w{i}")


def push_twice(xs: list[int], ys: list[int]) -> None:
    xs.append(1)
    ys.append(2)


def fill_rec(xs: list[int], n: int) -> None:
    if n == 0:
        return
    xs.append(n)
    fill_rec(xs, n - 1)


def grow(xs: list[int]) -> int:
    xs += [4, 5]
    return len(xs)


def main() -> int:
    seed: list[int] = []
    acc: Acc = Acc(seed)
    print(len(seed), seed[0], acc.n)
    vs: list[int] = []
    for k in range(3, 8, 2):
        try:
            acc.fill(vs, k)
        except ValueError:
            print("caught at", k)
    print(len(vs), vs[0], vs[1], vs[len(vs) - 1])
    other: list[int] = [8, 9]
    print(acc.merge(vs, other), len(vs))
    d: dict[str, int] = {}
    s: set[int] = set()
    words: list[str] = ["a"]
    acc.tally(d, s, words)
    print(d["x"], len(s), len(words), words[1], words[3])
    zs: list[int] = []
    push_twice(zs, zs)
    print(len(zs), zs[0], zs[1])
    fill_rec(zs, 50)
    print(len(zs), zs[51])
    print(grow(zs), len(zs))
    return 0


if __name__ == "__main__":
    main()
