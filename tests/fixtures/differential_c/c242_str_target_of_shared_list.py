"""C242: a loop target keeps its text when the body changes the list[str] through another name."""


def clobber(a: list[str], b: list[str]) -> int:
    n: int = 0
    for w in a:
        b[0] = "replaced by something long enough for the heap " + str(n)
        b.append("more")
        n += len(w)
        print(w)
        if n > 200:
            break
    return n


class Box:
    def __init__(self, xs: list[str]) -> None:
        self.xs: list[str] = xs

    def wipe(self) -> int:
        self.xs[0] = "wiped text that is also long enough to live on the heap"
        return 1


def main() -> None:
    xs: list[str] = ["the first text, which is long enough for the heap", "second"]
    print(clobber(xs, xs))
    ys: list[str] = ["another text, which is long enough for the heap", "b"]
    zs: list[str] = ys
    for w in ys:
        zs[0] = "gone gone gone gone gone gone gone gone gone gone"
        print(w)
    b: Box = Box(["a boxed text which is long enough to live on the heap"])
    held: list[str] = b.xs
    for w2 in held:
        k: int = b.wipe()
        print(w2, k)
    d: dict[str, list[str]] = {"k": ["a dict text which is long enough to live on the heap"]}
    row: list[str] = d["k"]
    for w3 in row:
        d["k"][0] = "changed through the dict, and long enough for the heap"
        print(w3)
    print(row, held, zs)


if __name__ == "__main__":
    main()
