"""C403: Enum members, name, value, comparison, iteration, lookup, dict keys and sets."""

from enum import Enum, auto


class Color(Enum):
    """Colours."""

    RED = 1
    GREEN = 2
    BLUE = 3
    CRIMSON = 1

    def is_warm(self) -> bool:
        return self is Color.RED or self in (Color.CRIMSON,)

    @property
    def label(self) -> str:
        return self.name.lower() + ":" + str(self.value)

    @classmethod
    def first(cls) -> "Color":
        for c in cls:
            return c
        return cls.RED

    @staticmethod
    def count() -> int:
        return len(Color)


class State(Enum):
    IDLE = "idle"
    BUSY = "busy"

    def flip(self) -> "State":
        return State.BUSY if self == State.IDLE else State.IDLE


class Step(Enum):
    A = auto()
    B = auto()
    C = 10
    D = auto()


def pick(n: int) -> Color:
    if n == 0:
        return Color.RED
    return Color(n)


def show(c: Color = Color.GREEN) -> str:
    return f"{c} {c.name} {c.value}"


def main() -> None:
    c = pick(2)
    print(c, repr(c), c.name, c.value, show(), show(Color.BLUE))
    print(c == Color.GREEN, c is Color.GREEN, c != Color.RED, Color.CRIMSON is Color.RED, Color.CRIMSON)
    print(Color.RED.is_warm(), c.is_warm(), c.label, Color.first(), Color.count())
    for s in State:
        print(s, s.value, s.flip(), len(s.value))
    print([x.name for x in Color], list(Step), len(Step), Step.D.value)
    print(State("busy"), State["IDLE"], Color["CRIMSON"])
    name = "GREEN"
    print(Color[name])
    try:
        print(Color(9))
    except ValueError as e:
        print("bad", e)
    try:
        print(State("none"))
    except ValueError as e:
        print("bad", e)
    try:
        print(Color["PINK" + ""])
    except KeyError as e:
        print("key", e)
    d: dict[Color, int] = {Color.RED: 1}
    d[c] = 5
    d[Color.GREEN] += 2
    for k, v in d.items():
        print(k, v)
    print(d, c in d, Color.BLUE in d, d.get(Color.BLUE, -1), d[Color.CRIMSON])
    seen: set[State] = set()
    seen.add(State.IDLE)
    seen.add(State("idle"))
    print(len(seen), State.IDLE in seen, State.BUSY in seen)
    counts = {s: 0 for s in State}
    counts[State.BUSY] += 1
    print(counts)
    xs = [Color.RED, c, Color.RED]
    print(xs, xs.count(Color.RED), xs.index(c), c in xs, Color.BLUE in xs)
    print(sorted(xs, key=lambda x: -x.value), max(Color, key=lambda x: x.value))
    try:
        print(d[Color.BLUE])
    except KeyError as e:
        print("missing", e)
    print("yes" if c else "no", isinstance(c, Color), type(c).__name__)


if __name__ == "__main__":
    main()
