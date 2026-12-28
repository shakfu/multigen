"""C669: REFUSED: popitem() of the result of a call."""


def g() -> dict[str, int]:
    return {"a": 1}


print(g().popitem())
