from dataclasses import dataclass
from typing import Optional

LOG = "start"
WIDE = "é"


def swap_log(n: int) -> str:
    global LOG
    LOG = "x" * n + "é"
    return LOG[0]


def read_log() -> str:
    out = LOG[0] + str(len(LOG))
    for n in (3, 4, 3, 5, 5):
        swap_log(n)
        out += LOG[-1] + LOG[len(LOG) - 2] + str(len(LOG))
    return out


def grow_log() -> None:
    global LOG
    for i in range(5):
        LOG += str(i)
        swap = LOG[i]
        LOG += swap_log(i + 1)
        LOG += LOG[-1]
    print(LOG, len(LOG))


class Box:
    def __init__(self, text: str) -> None:
        self.text: str = text
        self.other: str = "o"
        self.maybe: Optional[str] = None

    def change(self, s: str) -> str:
        self.text = s
        return s[-1]

    def grow(self, s: str) -> str:
        self.text += "0123456789012345678901234567890"
        self.text += s
        return s

    def order(self) -> None:
        self.text += self.change("changed")
        print(self.text, len(self.text), self.text[-1])

    def both(self) -> None:
        self.text, self.other = self.other + "1", self.text + "2"
        print(self.text[0], len(self.text), self.other[-1], len(self.other))

    def each(self) -> str:
        out = ""
        for c in self.text:
            self.text += c
            out += c + self.text[0]
        return out + str(len(self.text))

    def opt(self) -> None:
        self.maybe = "ab"
        self.maybe += "é"
        print(self.maybe, len(self.maybe), self.maybe[2])
        self.maybe = None
        print(self.maybe)


@dataclass
class Row:
    name: str
    n: int = 0


def closure(text: str) -> str:
    def set_it(n: int) -> None:
        nonlocal text
        text = "é" * n + "z"

    def show() -> str:
        return text[-1] + str(len(text))

    out = text[0]
    for n in (1, 2, 2, 1):
        set_it(n)
        out += text[0] + str(len(text)) + show()
        text += "q"
        out += text[-1] + str(len(text)) + show()
    return out


def matched(x: tuple[str, str]) -> str:
    s = "first"
    out = s[0]
    match x:
        case (s, "b"):
            out += s[0] + str(len(s))
        case (s, t):
            out += s[-1] + str(len(s)) + t
    return out + s[0] + str(len(s))


def lam(s: str, xs: list[str]) -> str:
    out = s[0] + str(len(s))
    best = max(xs, key=lambda s: len(s) + ord(s[0]))
    ys = sorted(xs, key=lambda t: t[-1] + s[0])
    return out + best + "".join(ys) + s[-1] + str(len(s))


def optional(s: Optional[str]) -> int:
    if s is None:
        s = "none"
    s += "é"
    n = len(s)
    s = s[1:]
    return n * 100 + len(s)


def walrus(xs: list[str]) -> str:
    out = ""
    s = "start"
    out += s[0]
    for x in xs:
        if len(s := x + "é") > 2:
            out += s[-1] + s[0] + str(len(s))
    a, b = "ab", "cde"
    for _ in range(3):
        a, b = b + "é", a
        out += a[0] + str(len(a)) + b[-1] + str(len(b))
    return out


def alias(s: str) -> str:
    t = s
    s += "x"
    u = s
    s += "yyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyy"
    t += s
    return t + "|" + u + "|" + s + str(len(t)) + str(len(u))


def main() -> None:
    print(read_log())
    grow_log()
    b = Box("text")
    print(b.change(b.text), b.grow(b.text), b.text, len(b.text))
    print(b.text, b.grow("é"), b.text, b.text[-1])
    keep = b.text
    b.grow("k")
    print(keep, len(keep))
    b.order()
    b.both()
    b.both()
    b.each()
    b.change("aé")
    print(b.each(), len(b.text))
    b.opt()
    r = Row("née")
    print(len(r.name), r.name[1])
    q = Row(r.name, 2)
    r.name += "x"
    q.name += "yy"
    print(r, q, len(r.name), len(q.name), q.name[-1])
    rs = [Row("a" * i) for i in range(1, 5)]
    for r in rs:
        r.name += r.name
        r.name += "é"
        print(r.name[-1], len(r.name), r.name[0:2])
    rs[1].name += "w"
    rs[1].name, rs[2].name = rs[2].name, rs[1].name
    print(len(rs[1].name), rs[2].name[-1], [len(r.name) for r in rs])
    print(closure("abc"))
    print(matched(("alpha", "b")), matched(("beta", "c")))
    print(lam("hé", ["aa", "bé", "ccc"]))
    print(optional(None), optional("abc"), walrus(["a", "bc", "déf"]), alias("s"))


main()
