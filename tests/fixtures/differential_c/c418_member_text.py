"""C418: an exception and sys.exit() show str() of a member, which is not always its value."""

import sys
from enum import Enum, IntEnum, StrEnum


class Mode(str, Enum):
    READ = "r"


class Tone(StrEnum):
    LOW = "low"


class Level(IntEnum):
    TOP = 4

    def __str__(self) -> str:
        return "~" + self.name


def leave(tone: Tone | None) -> None:
    try:
        sys.exit(tone)
    except SystemExit as e:
        print(f"[{e}]")


def fail(kind: int) -> None:
    if kind == 0:
        raise ValueError(Mode.READ)
    if kind == 1:
        raise ValueError(Tone.LOW)
    if kind == 2:
        raise ValueError(Level.TOP)
    sys.exit(Mode.READ)


def main() -> None:
    leave(Tone.LOW)
    leave(None)
    for kind in range(4):
        try:
            fail(kind)
        except (ValueError, SystemExit) as e:
            print(e)
    print(f"{Level.TOP} {Level.TOP:>4} {Mode.READ:>10} {Tone.LOW:>5}")
    sys.exit(Level.TOP.value)


if __name__ == "__main__":
    main()
