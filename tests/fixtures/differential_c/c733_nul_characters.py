"""C733: a str may hold NUL characters: literals, chr(0), order, methods, formats, files, input."""

import sys
from dataclasses import dataclass


@dataclass(order=True)
class Item:
    name: str
    n: int = 0


def pick(state: list[int], n: int) -> int:
    state[0] = (state[0] * 1103515245 + 12345) % 2147483648
    return (state[0] >> 8) % n


def made(state: list[int]) -> str:
    out = ""
    for _ in range(pick(state, 6)):
        out += ["\0", "a", "b", "\x01", "é", " ", "\0\0", "\x7f"][pick(state, 8)]
    return out


def main() -> None:
    a = chr(0) + "a"
    b = "\0"
    print(len(a), len(b), len("x\0y\0"), a == "\0a", b == chr(0), b != "", bool(b), ord(b), ord(a[0]), a[1])
    print(repr(a), [a, b], {a: b}, (b, 1), f"{a!r}")
    print(a, b, "x\0y", sep="\0", end="|\0\n")
    print(f"<{a}>\0{len(a)}%", "%s\0%d" % (a, 3), "{}\0".format(b), f"{a:>5}|{a:<4}|{a:.1}|{a:*^7}")
    print(
        b < "a", b < "", "" < b, b < "\x01", "a\0" < "a", "a\0" > "a", "a\0b" < "a\x01", "\0\0" > "\0", max(a, "\x01")
    )
    words = ["b", "\0", "a\0", "", "a", "\0b", "é", "a\0\0", "\x01", "a b"]
    print(sorted(words), min(words), max(words), min(words[:3]))
    print(sorted(words, key=lambda w: (len(w), w)), sorted((w, i) for i, w in enumerate(words)))
    print(sorted(Item(w, i) for i, w in enumerate(words)))
    s = "a\0b\0\0c"
    print(s.split("\0"), s.replace("\0", "-"), s.find("\0"), s.rfind("\0"), s.count("\0"), "\0" in s, s.index("c"))
    print(
        repr(s.strip("\0a")), repr("\0x\0".strip("\0")), repr(s.upper()), repr(s.title()), repr(s[::-1]), repr(s[1:4])
    )
    print(repr("\0".join(["x", "y"])), repr("-".join("\0a")), repr("\0" * 3), s.startswith("a\0"), s.endswith("\0c"))
    print("\0".isascii(), "é\0".isascii(), "\0".isspace(), "\0".isalpha(), "1\0".isdigit())
    print({"\0": 1, "": 2}["\0"], len({"\0", "", "\0\0"}), repr("\0a".rjust(4, "\0") if len(b) else ""))
    try:
        print(int("1\0"))
    except ValueError as e:
        print(e)
    for bad in ["no\0file", "\0"]:
        try:
            with open(bad) as f:
                print(f.read())
        except ValueError:
            print("bad name")
    total = ""
    for c in s:
        total += c + str(ord(c))
    print(repr(total), len(total))
    with open("n.txt", "w") as f:
        print(f.write(s + "\n"), f.write("\0"))
        print("p\0q", file=f)
    with open("n.txt") as f:
        text = f.read()
    print(repr(text), len(text))
    with open("n.txt") as f:
        print([len(line) for line in f])
    state = [5]
    texts = [made(state) for _ in range(200)]
    print(sorted(texts))
    for i in range(0, 198):
        x, y = texts[i], texts[i + 1]
        t = x + y
        print(
            x < y, x <= y, x == y, len(t), repr(t[1:3]), t.find(y, 1), repr(t.replace("\0", "")), repr(t[-1:]), end=";"
        )
    print()
    print(repr(sys.stdin.readline()), repr(sys.stdin.read()))


main()
