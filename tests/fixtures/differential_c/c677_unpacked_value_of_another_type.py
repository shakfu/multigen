"""C677: REFUSED: `**d` gives a str parameter an int."""


def f(a: str, b: int = 0) -> None:
    print(a, b)


f(**{k: 1 for k in ["a"]})
