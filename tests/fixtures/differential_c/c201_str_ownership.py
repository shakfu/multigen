"""C201: str locals, parameters, fields and loop targets own their text; no read sees freed text."""

from dataclasses import dataclass


@dataclass
class P:
    name: str
    n: int


class Box:
    def __init__(self, label: str) -> None:
        self.label: str = label + "!"

    def rename(self, label: str) -> str:
        old: str = self.label
        self.label = label
        return old

    def show(self) -> str:
        return f"<{self.label}>"


def tag(k: int) -> str:
    return "k" + str(k)


def ident(s: str) -> str:
    return s


def trim(s: str) -> str:
    s = s.strip()
    s += "."
    return s


def pick(words: list[str], i: int) -> str:
    return words[i]


def fail(s: str) -> int:
    t: str = s + "x"
    if len(t) > 2:
        raise ValueError(t + "bad")
    return len(t)


def main() -> None:
    s: str = ""
    for i in range(5):
        s = f"{i}:{tag(i)}"
        t = s.upper()
        if i == 2:
            continue
        print(s, t, ident(t), trim("  " + t + " "))
    b = Box("a" + s)
    print(b.rename(b.label + "z"), b.show(), b.rename(b.label), b.label)
    words: list[str] = "x yy zzz".split()
    last: str = ""
    for w in words:
        last = w
        for ch in w:
            if ch == "z":
                break
            last += ch
    print(last, pick(words, 1), words)
    p = P("n" + str(3), 4)
    q = p.name
    p.name = "other"
    print(p.name, q, [w + "1" for w in words])
    for i in range(3):
        try:
            print(fail(tag(i)[1:] if i == 0 else tag(i)))
        except ValueError:
            print("caught", i)
    while len(s + "a") < 9:
        s += "b"
    print(s)


if __name__ == "__main__":
    main()
