"""C100: a container first bound inside a block (if, loop, while, try) is read after it."""


def build(n: int) -> list[int]:
    out: list[int] = []
    for i in range(n):
        out.append(i * 3)
    return out


def main() -> int:
    n: int = 3
    for i in range(n):
        names: list[str] = ["a", "b"]
        d: dict[str, int] = {}
        d["k"] = i
        s: set[int] = {i, i + 1}
        names.append("c")
    print(len(names), names[2], d["k"], len(s))
    if n > 1:
        ys = [x * 2 for x in range(n)]
        m: dict[str, int] = {"q": 1}
        fl: dict[int, float] = {1: 0.5}
    else:
        ys = [0]
        m: dict[str, int] = {"r": 2}
        fl: dict[int, float] = {}
    print(len(ys), ys[n - 1], len(m), m["q"], fl[1])
    k: int = 0
    while k < 2:
        zs = build(k + 2)
        words = "x y z".split()
        k += 1
    print(len(zs), zs[len(zs) - 1], len(words))
    try:
        got: list[int] = build(4)
        if n > 2:
            raise ValueError("v")
    except ValueError:
        print("caught", len(got), got[3])
    for j in range(2):
        acc: list[int] = []
        acc.append(j)
        acc.append(j * 10)
    print(acc[0], acc[1], len(acc))
    return 0


if __name__ == "__main__":
    main()
