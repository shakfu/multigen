"""C376: an exception that carries a line number."""

from dataclasses import dataclass


class ParseError(ValueError):
    """Bad text."""

    def __init__(self, line: int, text: str = "?") -> None:
        self.line = line
        super().__init__(f"line {line}: {text}")


@dataclass
class Tok:
    kind: str
    text: str


def parse(s: str) -> list[Tok]:
    out: list[Tok] = []
    for i, w in enumerate(s.split()):
        if w == "!":
            raise ParseError(i)
        if w == "?":
            raise ParseError(i, text=w)
        out.append(Tok("w", w))
    return out


def main() -> None:
    for s in ["a b", "a !", "x y ?"]:
        try:
            print(len(parse(s)))
        except ParseError as e:
            print(e, e.line)
            line = e.line
            print(line + 1)
        else:
            print("fine")


if __name__ == "__main__":
    main()
