from dataclasses import dataclass

LOG = "log"


def grow() -> str:
    global LOG
    LOG += "+"
    return "g"


def use(s: str) -> str:
    grow()
    return s + "/" + str(len(s)) + s[-1]


def pair(a: str, b: str) -> str:
    return a + b


@dataclass
class T:
    text: str = "t"

    def add(self) -> str:
        self.text += "-"
        return "a"

    def use(self, s: str) -> str:
        self.add()
        return s + str(len(s)) + self.text[-1]

    def get(self) -> str:
        return self.text


def other(t: T, s: str) -> str:
    t.add()
    t.text += "o"
    return s


def main() -> None:
    t = T()
    kept: list[str] = []
    d: dict[str, int] = {}
    for i in range(12):
        print(use(LOG), LOG, grow(), LOG, pair(LOG, grow()), LOG + grow() + LOG)
        print(t.use(t.text), t.text, t.add(), t.text, pair(t.text, t.add()), t.text + t.add() + t.text)
        print(other(t, t.text), t.get() + t.add(), f"{t.text}{t.add()}{t.text}", [t.text, t.add(), t.text])
        kept.append(t.text)
        d[t.text] = i
        held = t.get()
        t.add()
        print(held == t.text, (t.text, t.add()), t.text == t.text + "", t.text.find(t.add()))
        u = T(t.text)
        t.add()
        print(u.text, len(u.text), max(t.text, t.add() + "z"), t.text if t.add() else "")
        n = 0
        for c in t.text:
            t.text += c
            n += 1
        print(n, len(t.text))
        t.text = t.text[:9]
        s = t.text
        s += s
        a = s
        s += "1"
        b = s
        s += "2"
        print(a, b, s)
    print(kept, d)


main()
