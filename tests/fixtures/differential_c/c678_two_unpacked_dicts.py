"""C678: REFUSED: `**a, **b` in one call."""


def f(**kw: int) -> None:
    print(kw)


a = {"x": 1}
f(**a, **{k: 1 for k in ["a"]})
