"""C682: NamedTuples in dataclasses, tuples and themselves, sorted, matched and taken apart."""

import typing
from dataclasses import dataclass
from enum import Enum


class Kind(Enum):
    A = 1
    B = 2


class Tok(typing.NamedTuple):
    kind: Kind
    text: str
    pos: tuple[int, int] = (0, 0)


class Tree(typing.NamedTuple):
    label: str
    kids: "list[Tree]"
    register: str = "k"


@dataclass
class Box:
    tok: Tok
    more: list[Tok]


ORIGIN = Tok(Kind.A, "origin")


def depth(t: Tree) -> int:
    return 1 + max([depth(k) for k in t.kids], default=0)


def show(t: Tok) -> str:
    match t:
        case Tok(Kind.A, text):
            return f"a {text}"
        case (Kind.B, "x", (r, c)):
            return f"bx {r} {c}"
        case Tok(text=s, pos=(0, _)):
            return f"zero {s}"
        case _:
            return "other"


def lex(s: str) -> list[Tok]:
    out: list[Tok] = []
    for i, ch in enumerate(s):
        out.append(Tok(Kind.A if ch.isalpha() else Kind.B, ch, (i, i + 1)))
    return out


def main() -> None:
    t = Tree("a", [Tree("b", []), Tree("c", [Tree("d", [])])])
    print(depth(t), t.kids[1].kids[0].label, t.register, t)
    print(show(ORIGIN), show(Tok(Kind.B, "x", (3, 4))), show(Tok(Kind.B, "y")), show(Tok(Kind.B, "y", (1, 1))))
    toks = lex("a1b")
    print(toks)
    box = Box(toks[0], toks)
    print(box.tok.text, box.more[1].pos[1], box == Box(toks[0], toks))
    kind, text, (r, c) = toks[2]
    print(kind, text, r, c, ORIGIN.pos)
    by: dict[str, Tok] = {k.text: k for k in toks}
    print(sorted(by), by["1"].kind.name)
    while toks:
        k = toks.pop()
        print(k.text, end=" ")
    print()
    try:
        by["zz"]
    except KeyError as e:
        print(e)
    print([k.text for k in sorted(by.values(), key=lambda q: (q.pos, q.text))])


main()
