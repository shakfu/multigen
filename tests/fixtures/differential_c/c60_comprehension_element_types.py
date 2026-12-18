"""C60: comprehensions build lists of the element type they produce, and len() takes a returned list.

A comprehension of str built `vec_str`, which is never declared; `w + "!"` was typed int.
`k, v in d.items()` was refused unless the map was int-to-int. `len(f(d))` passed the returned
struct where a pointer was expected. Each failed to build.
"""


def f(d: dict[int, float]) -> list[float]:
    return [v for k, v in d.items()]


def g(d: dict[int, float]) -> list[float]:
    return [v * 2.0 for k, v in d.items() if k > 1]


def main() -> int:
    d: dict[int, float] = {1: 0.5, 2: 1.5, 3: 2.5}
    xs: list[float] = g(d)
    print(len(f(d)), xs[0], xs[1])
    e: dict[str, float] = {"a": 1.0, "b": 2.0}
    keys: list[str] = [k for k, v in e.items()]
    print(keys[0], keys[1])
    words: list[str] = ["tea", "jam", "bun"]
    ys: list[str] = [w for w in words]
    zs: list[str] = [w + "!" for w in words if w != "jam"]
    print(len(ys), ys[0], zs[0], zs[1], len(zs))
    return 0


if __name__ == "__main__":
    main()
