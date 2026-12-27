"""C442: refused: a pattern that the type of the subject never matches."""


def kind(x: int) -> str:
    match x:
        case str():
            return "text"
        case _:
            return "number"


print(kind(1))
