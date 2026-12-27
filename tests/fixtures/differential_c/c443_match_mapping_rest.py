"""C443: refused: a pattern that keeps the other items of a dict."""


def other(d: dict[str, int]) -> int:
    match d:
        case {"a": a, **rest}:
            return a + len(rest)
    return 0


print(other({"a": 1, "b": 2}))
