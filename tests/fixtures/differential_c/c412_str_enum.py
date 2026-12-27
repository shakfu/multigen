"""C412: members of a StrEnum, (str, Enum) and (int, Enum)."""

from enum import Enum, StrEnum, auto


class Color(StrEnum):
    RED = "red"
    GREEN = auto()
    BLUE = "blue"

    def loud(self) -> str:
        return self.upper() + "!"


class Mode(str, Enum):
    READ = "r"
    WRITE = "w"


class Size(int, Enum):
    S = 1
    L = 3


def show(s: str) -> str:
    return "<" + s + ">" + f"{s}" + str(len(s))


def opens(mode: str) -> bool:
    return mode == "r" or mode.startswith("w")


def main() -> None:
    c = Color.RED
    print(c, c.value, c.name, c == "red", "blue" == c, c != "x", c + "dish", c.upper(), c.loud(), len(c), c[0])
    print(show(Color.GREEN), show(c), f"{c:>8}|", c < Color.BLUE, "e" in c, c in "a red car")
    print(", ".join(Color), " ".join([Color.RED, Color.BLUE]), sorted(Color), max(Color))
    print(Color("blue"), Color["GREEN"], [x.value for x in Color], list(Color))
    m = Mode.READ
    print(m, m.value, m == "r", str(m), f"{m}", f"{m:>12}|", [m], opens(m), opens(Mode.WRITE), m + "b")
    s = Size.L
    print(s, s + 1, s > 2, [s], s.value, f"{s}", Size.S < s)
    d = {"red": 1, "blue": 2}
    print(d[c], d.get(Color.BLUE, 0), c in d)
    e: dict[Color, list[Mode]] = {Color.RED: [Mode.READ], Color.BLUE: []}
    e[Color.BLUE].append(Mode.WRITE)
    print(e, Color.RED in e)
    for ch in c:
        print(ch)
    text = "the " + c
    print(text)
    parts = {Color.RED, Color.RED}
    print(len(parts), sorted(parts))


if __name__ == "__main__":
    main()
