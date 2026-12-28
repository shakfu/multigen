"""C487: text forms with effects, temporaries and lifetimes."""

import sys

LINE = "{:<6}{:>8.2f}"


class Log:
    def __init__(self) -> None:
        self.lines: list[str] = []

    def add(self, s: str) -> int:
        self.lines.append("%03d:%s" % (len(self.lines), s))
        return len(self.lines)


def table(rows: list[tuple[str, float]]) -> str:
    return "\n".join(LINE.format(name, v) for name, v in rows)


def widths(words: list[str]) -> int:
    return max(len(w) for w in words)


def main() -> None:
    log = Log()
    print("{1} {0}".format(3, len(log.lines)), "%d-%d" % (log.add("a"), log.add("b")))
    print("%s" % log.lines, log.lines)
    print(table([("x", 1.5), ("yy", 22.25)]))
    words = ["a", "bcd", "ef"]
    w = widths(words)
    for s in words:
        print(f"[{s:<{w}}] [{s:>{len(s) + 1}}] [{s:^{w + 2}}]")
    d: dict[str, str] = {}
    for n in range(3):
        d["k{}".format(n)] = "v%d" % (n * n)
        d[f"{n:>03}"] = bin(n)
    print(d, sorted(d, key=lambda k: "%s" % d[k]))
    text = ""
    for n in range(1000):
        text = "{:0>4x}{:+}".format(n, n)
    print(text, "a" in "%s" % words, len("%5d" % 3), "%d" % 3 == "3", ("%s" % "x").upper())
    match divmod(17, 5):
        case (3, r):
            print("r", r)
        case _:
            print("no")
    q, *rest = divmod(9, 4)
    print(q, rest, divmod(9, 4)[1], divmod(-9.5, 4)[0])
    if (t := round(2.5)) == 2 and round(t / 3, 3) == 0.667:
        print("%.3f" % (t / 3), file=sys.stdout)
    print("%.2f%%" % (100 * 1 / 3), "%s=%r;" % ("k", "v") * 2)
    try:
        print(divmod(1, len(rest) - 1))
    except ZeroDivisionError:
        print("zero")


main()
