"""C199: operands, call arguments, indices and stores run left to right, each once."""


class Counter:
    def __init__(self) -> None:
        self.n: int = 0
        self.xs: list[int] = [0, 0, 0, 0, 0, 0]
        self.name: str = "c"

    def bump(self) -> int:
        self.n += 1
        return self.n

    def add(self, a: int, b: int) -> "Counter":
        self.n = self.n * 10 + a - b
        return self

    def label(self, prefix: str) -> str:
        self.n += 1
        return f"{prefix}{self.n}"


class Pair:
    def __init__(self, a: int, b: int) -> None:
        self.a: int = a
        self.b: int = b


class Holder:
    def __init__(self, c: Counter) -> None:
        self.c: Counter = c

    def swap(self) -> int:
        old: int = self.c.n
        self.c = Counter()
        return old


def trace(name: str, value: int) -> int:
    print("trace", name, value)
    return value


def say(text: str) -> str:
    print("say", text)
    return text


def pair(a: int, b: int) -> int:
    return a * 10 + b


def join3(a: str, b: str, c: str) -> str:
    return f"{a}|{b}|{c}"


def grow(xs: list[int]) -> int:
    for i in range(40):
        xs.append(i)
    return len(xs)


def total(xs: list[int], extra: int) -> int:
    return len(xs) + extra


def drop(words: list[str]) -> str:
    for i in range(40):
        words.append("w")
    words[0] = "changed"
    return "dropped"


def operands(c: Counter) -> None:
    print(pair(c.bump(), c.bump()))
    x: int = c.bump() - c.bump()
    y: int = c.bump() * 100 + c.n
    print(x, y, c.n + c.bump(), c.n - c.bump() - c.n)
    print(c.bump() < c.bump(), c.n == c.bump(), c.bump() ** 2 % c.bump())
    z: float = c.bump() / c.bump()
    print(z, c.bump() // c.bump(), 2.5 * c.bump() - c.bump())
    print(join3(c.label("a"), c.label("b"), str(c.n)))
    print(c.label("x") == c.label("x"), c.label("p") + c.name + c.label("q"))


def receivers(c: Counter) -> None:
    c.n = 0
    print(c.add(c.bump(), c.bump()).add(c.bump(), c.n).n)
    p: Pair = Pair(c.bump(), c.bump())
    print(p.a - p.b)
    print(
        say("abcabc").replace(say("b"), say("X")),
        say("hello")[trace("i", 1)],
        say("hello")[trace("lo", 1) : trace("hi", 4)],
    )
    print(max(trace("m1", 3), trace("m2", 9)), min(c.bump(), c.bump()))


def stores(c: Counter) -> None:
    c.n = 0
    c.xs[c.bump()] = c.bump()
    print(c.xs, c.n)
    c.n += c.bump()
    c.n = c.n - c.bump()
    c.name += c.label("s")
    print(c.n, c.name)
    xs: list[int] = [1, 2]
    xs[0] = grow(xs)
    xs[-1] = grow(xs)
    print(xs[0], xs[-1], len(xs), xs[grow(xs) - 1])
    grid: list[list[int]] = [[1, 2], [3, 4]]
    grid[trace("row", 1)][trace("col", 0)] = trace("value", 7)
    print(grid, grid[trace("r", 1)][trace("c", 0)] + trace("t", 1))
    d: dict[int, int] = {trace("k1", 1): trace("v1", 2), trace("k2", 3): trace("v2", 4)}
    d[trace("key", 5)] = trace("val", 6)
    e: dict[str, int] = {say("a"): trace("va", 1)}
    e[say("b")] = trace("vb", 2)
    f: dict[int, int] = {trace("ck", i): trace("cv", i * i) for i in range(2)}
    print(d, e, f, d[trace("read", 5)] - trace("after", 1))
    h: Holder = Holder(c)
    h.c.n = 5
    h.c.n = h.swap()
    print(h.c.n, c.n)


def containers(c: Counter) -> None:
    xs: list[int] = [1, 2, 3]
    print(total(xs, grow(xs)), xs[0] + grow(xs), len(xs) - grow(xs))
    words: list[str] = ["first", "second"]
    print(join3(words[0], drop(words), words[0]))
    c.n = 0
    print([c.bump(), c.bump()], [c.bump()] + [c.bump()], c.bump() - c.n)
    for i in range(trace("start", 1), trace("stop", 6), trace("step", 2)):
        print("i", i)


def printing(c: Counter) -> None:
    print(1, 2, 3, sep=say("-"))
    print(c.bump(), c.n, sep=c.label("/"), end=c.label("<") + "\n")
    print("one", end=say("!") + "\n", sep=say("?"))


def main() -> None:
    c: Counter = Counter()
    operands(c)
    receivers(c)
    stores(c)
    containers(c)
    printing(c)


if __name__ == "__main__":
    main()
