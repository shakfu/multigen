"""C404: Enum members in dataclasses, tuples, globals, defaults and optional values."""

import enum
from dataclasses import dataclass


@enum.unique
class Kind(enum.Enum):
    NUM = "number"
    OP = "operator"
    END = "end"


@dataclass
class Token:
    kind: Kind
    text: str
    weight: float = 0.5


@dataclass
class Opt:
    kind: Kind = Kind.END


class Light(enum.Enum):
    RED = (30, "stop")
    GREEN = (20, "go")

    def seconds(self) -> int:
        return self.value[0]


NEXT: dict[Light, Light] = {Light.RED: Light.GREEN, Light.GREEN: Light.RED}
current = Light.RED
history: list[tuple[Light, int]] = []


def advance() -> None:
    global current
    history.append((current, current.seconds()))
    current = NEXT[current]


def tokens(text: str) -> list[Token]:
    made: list[Token] = []
    for part in text.split():
        kind = Kind.NUM if part.isdigit() else Kind.OP
        made.append(Token(kind, part))
    made.append(Token(Kind.END, ""))
    return made


def find(text: str, kind: Kind) -> Kind | None:
    for t in tokens(text):
        if t.kind is kind:
            return t.kind
    return None


for _ in range(3):
    advance()
print(history, current, current.value[1])
groups: dict[Kind, list[str]] = {}
for t in tokens("1 + 22 * 3"):
    groups.setdefault(t.kind, []).append(t.text)
print(groups)
print(find("1 2", Kind.OP) is None, find("1 +", Kind.OP), Opt().kind, Opt(Kind.NUM).kind.value)
grid: dict[tuple[Kind, int], str] = {(Kind.NUM, 1): "a"}
grid[(Kind.OP, 1)] = "b"
print(grid, (Kind.OP, 1) in grid, (Kind.OP, 2) in grid)
last: Kind | None = None
for k in Kind:
    if last is not None:
        print(last.name, "->", k.name)
    last = k
print(Kind.OP.value.upper(), Kind.NUM.name)
print((Kind.NUM, 1) == (Kind.NUM, 1), [Kind.NUM] == [Kind.NUM], {k.value: k for k in Kind})
