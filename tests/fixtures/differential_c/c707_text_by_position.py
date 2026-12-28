from dataclasses import dataclass


class Scanner:
    def __init__(self, text: str) -> None:
        self.text: str = text
        self.at: int = 0

    def next(self) -> str:
        c: str = self.text[self.at]
        self.at += 1
        return c

    def done(self) -> bool:
        return self.at >= len(self.text)

    def more(self, s: str) -> None:
        self.text += s

    def swap(self, s: str) -> None:
        self.text = s
        self.at = 0


class Deep(Scanner):
    def last(self) -> str:
        return self.text[-1]


@dataclass
class Line:
    words: str = "one"


def scan(text: str) -> tuple[int, int]:
    found = 0
    i = 0
    while i < len(text):
        if text[i] == "é" or text[i] == "x":
            found += 1
        i += 1
    return found, i


def backwards(text: str) -> str:
    out = ""
    for i in range(len(text) - 1, -1, -1):
        out += text[i]
    return out


def jumps(text: str) -> str:
    n = len(text)
    out: list[str] = []
    k = 7
    for _ in range(40):
        k = (k * 31 + 11) % n
        out.append(text[k] + text[-k - 1] + text[k : k + 3] + text[-k:][:1])
    return "|".join(out)


def rebound(text: str) -> str:
    out = text[0]
    text = text.strip()
    out += text[0]
    text = text + "!"
    out += text[len(text) - 1]
    for word in ["alpha", "beta", "gamma"]:
        text = word
        out += text[1] + str(len(text))
    if len(out) > 3:
        text = "z" + text
        out += text[0]
    return out


def in_blocks(lines: list[str]) -> list[str]:
    out: list[str] = []
    for i in range(len(lines)):
        line = lines[i]
        part = line[1:]
        if len(part) > 2:
            part += part
            part += part[0]
        out.append(part + str(len(part)) + line[0])
    return out


def guarded(text: str) -> str:
    out = "s"
    for i in (0, 3, 99, 1):
        try:
            out += text[i]
            text += "é"
            out += str(len(text))
            if i == 1:
                raise ValueError(text[-1])
        except IndexError as e:
            out += f"<{e}>" + str(len(text)) + text[-1]
        except ValueError as e:
            out += str(e) + str(len(out))
    return out


def build(n: int) -> str:
    s = ""
    for i in range(n):
        s += "ab"
        if i % 1000 == 0:
            s += "é" + s[-1] + str(len(s))
    return s


def main() -> None:
    for text in ("plain text x", "é", "日本語 text é with 𝄞 and x" * 3, "x" * 40 + "é" + "y" * 40):
        print(scan(text), backwards(text))
        print(jumps(text))
    print(rebound("  hello  "), in_blocks(["abc", "abcdef", "éa", "日本語日本"]))
    print(guarded("abcd"))
    s = build(3000)
    print(len(s), s[2000], s[-5:], s[1500:1510], s == build(3000), s.count("é"))
    d = Deep("ab")
    while not d.done():
        print(d.next(), end=" ")
        if len(d.text) < 6:
            d.more("é" + d.text[0])
    print(d.text, d.last())
    d.swap("日本")
    print(d.next(), d.next(), d.done(), len(d.text), d.text[0:1])
    line = Line()
    line.words += line.words
    line.words += line.words[1:]
    print(line, len(line.words), line.words[-1])
    rows = ["#" * 20 + "é.", "." * 30]
    print(rows[0][20], rows[0][21], rows[1][29], rows[0][-2], rows[0][18:21])
    try:
        print(rows[1][30])
    except IndexError as e:
        print(e)
    s = "ab"
    s += s
    s += s[1:]
    t = s
    s += "c"
    print(s, t, s != "ababbab", s == "ababbabc", "é" == rows[0][20])
    c = s[0]
    c += "é"
    print(c, len(c), s[0])


if __name__ == "__main__":
    main()
