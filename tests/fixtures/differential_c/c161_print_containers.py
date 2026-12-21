"""C161: print() of lists and dicts shows their repr, after every argument is evaluated."""


def grow(xs: list[int]) -> int:
    xs.append(9)
    return len(xs)


def nums() -> list[float]:
    return [0.1, 1e20, -0.0]


def main() -> int:
    xs: list[int] = [1, -2]
    print(xs, grow(xs))
    print("x", xs, sep="|", end="!\n")
    e: list[int] = []
    print(e, len(e))
    fs: list[float] = [1.5, 2.0, 3e-5]
    print(fs, nums())
    ws: list[str] = ["a'b", 'c"d', "\t\n", "é", "\x85", "both ' \""]
    print(ws)
    g: list[list[int]] = [[1, 2], [], [3]]
    print(g, g[0])
    gf: list[list[float]] = [[0.5]]
    print(gf)
    d: dict[str, int] = {"k": 1, "j": 2}
    d["a"] = 3
    print(d)
    di: dict[int, float] = {2: 0.5, 1: 1.0}
    print(di)
    ed: dict[str, float] = {}
    print(ed)
    words = "a b  c".split()
    print(words)
    return 0


if __name__ == "__main__":
    main()
